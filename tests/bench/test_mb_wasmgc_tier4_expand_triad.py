#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-tier4-expand triad (INV-QUAL-007): floated capturing
closures, base-library helpers, and boxed kernel parameters.

Defects (one constant, one local plus one use per unblocked shape on
real modules): ``MstgToWasmGc`` refused every local closure that
captured a local (``local closure captures locals (cannot lift)``)
even when every in-scope use was a saturated direct call --
``optFloatClosures`` (``Note [Floated capturing closures in WasmGC]``)
floats such closures to top level with their captures as leading
parameters, so the stock discovery observes only closed locals;
canonical cells kept saturated calls to the small closed worker
``GHC.Internal.Base.eqString`` whose definition never links in
(``unknown function``) -- ``optBaseHelpers`` (``Note [Base-library
helpers in WasmGC]``) retargets those sites to one synthesized
exact-meaning ``waseqString`` worker that lowers through the Tier-3
``eqChar#`` row; and the WASI paired driver refused any seed region
whose integer parameter (or seed) the region used only boxed
(``unresolved kernel reference``) -- ``materializeBoxed`` (``Note
[Boxed kernel parameters in WASI drivers]``) materializes one kernel
binder per such variable and reboxes its uses through the module's
own ``I#`` constructor. All three passes run inside the existing
pipeline (float innermost after base helpers; boxed materialization
inside seed outlining) with no new flags.

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (``HEAD``, resolved the same way
  as the tier4-b4 triad via ``git log -S`` on each marker) has none
  of the ``optFloatClosures`` / ``optBaseHelpers`` /
  ``materializeBoxed`` markers or their ``Note``\ s, and a probe
  built against overlaid pre-change sources refuses the three
  reproducer shapes with the exact pre-fix needles
  (``cannot lift``, ``unknown function``,
  ``unresolved kernel reference``); post-fix the same shapes compile
  (closures, ``eqString``) or analyze (driver spec) cleanly.
* positive (+): a probe through the REAL pipeline
  (``compileModule`` + ``verifyWasmGcBytes`` + ``layoutClosureModule``
  for the closure/helper shapes; ``analyzePairedDriver`` for the
  driver shape) compiles the direct float, the nested float, and the
  ``eqString`` retarget, pins the exact branch/local census and the
  ``+1`` / ``+2`` top-level group growth, pins the driver spec
  (params, kernel argument expressions, kernel binder spelling), and
  keeps everything deterministic; both touched modules typecheck
  ``-Wall -Werror`` clean; every new ``Note`` cross-reference
  resolves; the pass ordering is pinned in source; and the new code
  names no benchmark kernel (INV-QUAL-006).
* negative (-): higher-order uses, partial applications, recursive
  self-captures, multi-binding groups (float bails, stock
  ``cannot lift`` refusal survives), missing declarations and
  unsaturated ``eqString`` sites (module returned unchanged, stock
  ``unknown function`` refusal survives), and harness/void/unknown
  leaks in seed regions (quarantine ``refuse-wasmgc:``) all fail
  closed deterministically (never a crash, never a success).

External validation: the probe's ``dump`` mode writes one ``.wasm``
per compiled shape through the real binary writer; when
``wasm-tools`` or ``wasmtime`` is on ``PATH`` (and GHC is available
to build the probe) every dumped module must validate
(``wasm-tools validate``) and precompile (``wasmtime compile``).

INV-TEST-004: the fixtures are minimal compiler-behavior probes
mirroring ``StgToMstg`` output shapes (a capturing local closure
used by saturated call; an ``eqString``-shaped saturated call over
list/boolean/character declarations; a BenchmarkHarness-shaped
paired-driver entry whose region uses its parameter boxed-only),
not benchmark kernels; no benchmark, workload, or library symbol is
matched. ``BenchmarkHarness`` / ``GHC.Internal.Base`` idents appear
only as the analyzed shape vocabulary the two analyses are
specified over (the driver Note blesses shape-based analysis;
``eqString`` is base-library, not a benchmark kernel), and the new
lowering is scanned for every forbidden workload name.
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
EMITTER_SRC = WASMGHC / "MstgToWasmGc.hs"
DRIVER_SRC = WASMGHC / "WasmGcWasiDriver.hs"
TOUCHED = (EMITTER_SRC, DRIVER_SRC)

MARKERS = (
    ("native-hs/wasmgc/MstgToWasmGc.hs", "optFloatClosures"),
    ("native-hs/wasmgc/MstgToWasmGc.hs", "optBaseHelpers"),
    ("native-hs/wasmgc/WasmGcWasiDriver.hs", "materializeBoxed"),
)
NOTES = (
    (EMITTER_SRC, "Floated capturing closures in WasmGC"),
    (EMITTER_SRC, "Base-library helpers in WasmGC"),
    (DRIVER_SRC, "Boxed kernel parameters in WASI drivers"),
)

PACKAGES = [
    "base", "bytestring", "containers", "directory", "filepath",
    "process", "array", "time",
]

# Benchmark/workload spellings that must never appear in the new
# lowering or the probe fixtures (INV-QUAL-006: zero benchmark
# special-casing). Harness/base API modules (BenchmarkHarness,
# GHC.Internal.Base) are the analyzed shape vocabulary, not workload
# kernels, so they are not listed here.
FORBIDDEN_NAMES = (
    "fib", "tak", "collatz", "nqueens", "queens", "sieve", "bernoulli",
    "primes", "digits", "integrate", "rbTree", "thunkSieve", "wheeldiff",
)


def _ghc() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.14.1",
        Path.home() / ".ghcup" / "bin" / "ghc",
    ):
        if cand.exists():
            return str(cand)
    return shutil.which("ghc")


def _sdk_env() -> dict:
    env = dict(os.environ)
    for cand in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOS.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(cand).exists():
            env["LIBRARY_PATH"] = f"{cand}/usr/lib"
            break
    return env


def _pre_change_source(rel: str, marker: str) -> str:
    """Pre-change bytes of a tracked file (oldest commit changing
    the marker count, same convention as the tier4-b4 triad)."""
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
import MstgToWasmGc (compileModule, optBaseHelpers, optFloatClosures)
import WasmGcAst (Instr (..), WasmFunc (..), WasmModule (..))
import WasmGcClosureLayout (emitAndVerify, layoutClosureModule)
import WasmGcWasiDriver (PairedSpec (..), IntExpr (..), analyzePairedDriver)

liftedR :: MstgRep
liftedR = MstgRep "lifted"

intR :: MstgRep
intR = MstgRep "int"

charR :: MstgRep
charR = MstgRep "char"

dCon :: String -> MstgIdent
dCon name = MstgIdent (Just "test") (Just "T") "d" name Nothing Nothing

tCon :: String -> MstgIdent
tCon name = MstgIdent (Just "test") (Just "T") "t" name Nothing Nothing

mainIdent :: MstgIdent
mainIdent = MstgIdent (Just "test") (Just "T") "v" "main" Nothing Nothing

b :: String -> Integer -> [MstgRep] -> MstgBinder
b name ord reps = MstgBinder (localIdent name ord) reps Nothing

pVar :: MstgArg
pVar = MVarArg (localIdent "p" 40)

pExpr :: MstgExpr
pExpr = MVar (localIdent "p" 40)

oneParam :: [MstgBinder]
oneParam = [b "p" 40 [liftedR]]

twoParams :: [MstgBinder]
twoParams = [b "xs" 40 [liftedR], b "ys" 41 [liftedR]]

mkModule :: String -> [MstgBinder] -> MstgExpr -> MstgModule
mkModule name params body =
  MstgModule "test" name "wasmgc" "3.0" [] [] [] [] []
    [MBindGroup False [entry]]
  where
    entry = MstgBind
      (MstgBinder mainIdent [liftedR] (Just False))
      (MClosure "reentrant" "current" [] params body (Just [liftedR]) Nothing)

-- A local closure capturing @p@: every in-scope use is a saturated
-- direct call, so the float fires and the stock @cannot lift@
-- refusal disappears.
floatDirectBody :: MstgExpr
floatDirectBody =
  MLet False [MstgBind (b "j" 60 [liftedR])
    (MClosure "reentrant" "current" [] [b "x" 61 [liftedR]]
      pExpr (Just [liftedR]) Nothing)]
    (MApp (localIdent "j" 60) [pVar])

-- Nested capturing closures: the outer float fires first and the
-- inner float composes through the rewritten body.
floatNestedBody :: MstgExpr
floatNestedBody =
  MLet False [MstgBind (b "j1" 62 [liftedR])
    (MClosure "reentrant" "current" [] [b "x" 63 [liftedR]]
      pExpr (Just [liftedR]) Nothing)]
    (MLet False [MstgBind (b "j2" 64 [liftedR])
      (MClosure "reentrant" "current" [] [b "y" 65 [liftedR]]
        (MApp (localIdent "j1" 62) [MVarArg (localIdent "y" 65)])
        (Just [liftedR]) Nothing)]
      (MApp (localIdent "j2" 64) [pVar]))

floatHigherBody :: MstgExpr
floatHigherBody =
  MLet False [MstgBind (b "j" 66 [liftedR])
    (MClosure "reentrant" "current" [] [b "x" 67 [liftedR]]
      pExpr (Just [liftedR]) Nothing)]
    (MVar (localIdent "j" 66))

floatPartialBody :: MstgExpr
floatPartialBody =
  MLet False [MstgBind (b "j" 68 [liftedR])
    (MClosure "reentrant" "current"
      [] [b "x" 69 [liftedR], b "y" 70 [liftedR]]
      pExpr (Just [liftedR]) Nothing)]
    (MApp (localIdent "j" 68) [pVar])

floatRecBody :: MstgExpr
floatRecBody =
  MLet True [MstgBind (b "j" 71 [liftedR])
    (MClosure "reentrant" "current" [] [b "x" 72 [liftedR]]
      (MApp (localIdent "j" 71) [MVarArg (localIdent "x" 72)])
      (Just [liftedR]) Nothing)]
    (MApp (localIdent "j" 71) [pVar])

floatMultiBody :: MstgExpr
floatMultiBody =
  MLet False
    [ MstgBind (b "j" 73 [liftedR])
        (MClosure "reentrant" "current" [] [b "x" 74 [liftedR]]
          pExpr (Just [liftedR]) Nothing)
    , MstgBind (b "k" 75 [liftedR])
        (MClosure "reentrant" "current" [] [b "y" 76 [liftedR]]
          pExpr (Just [liftedR]) Nothing)
    ]
    (MApp (localIdent "j" 73) [pVar])

eqStringIdent :: MstgIdent
eqStringIdent =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Base") "v"
    "eqString" Nothing Nothing

listDataCons :: [MstgDataCon]
listDataCons =
  [ MstgDataCon (dCon "[]") (tCon "List") 0 0 (FieldReps [])
  , MstgDataCon (dCon ":") (tCon "List") 1 2
      (FieldReps [liftedR, liftedR])
  , MstgDataCon (dCon "True") (tCon "Bool") 0 0 (FieldReps [])
  , MstgDataCon (dCon "False") (tCon "Bool") 1 0 (FieldReps [])
  , MstgDataCon (dCon "C#") (tCon "Char") 0 1 (FieldReps [charR])
  ]

listTyCons :: [MstgTyCon]
listTyCons =
  [ MstgTyCon (tCon "List") [(dCon "[]", 0), (dCon ":", 1)]
  , MstgTyCon (tCon "Bool") [(dCon "True", 0), (dCon "False", 1)]
  , MstgTyCon (tCon "Char") [(dCon "C#", 0)]
  ]

mkEqModule :: String -> MstgExpr -> MstgModule
mkEqModule name body =
  (mkModule name twoParams body)
    { mstgDataCons = listDataCons, mstgTyCons = listTyCons }

xsVar :: MstgArg
xsVar = MVarArg (localIdent "xs" 40)

ysVar :: MstgArg
ysVar = MVarArg (localIdent "ys" 41)

eqDirectBody :: MstgExpr
eqDirectBody = MApp eqStringIdent [xsVar, ysVar]

eqPartialBody :: MstgExpr
eqPartialBody = MApp eqStringIdent [xsVar]

-- The driver entry shape: @main@ applies the harness runner to a
-- benchmark name and a single-parameter @prepare@ closure; the
-- parameter comes from one direct @parseParam@ thunk and the seed
-- lambda passes the boxed parameter straight to a top-level worker,
-- so only the boxed materialization closes the kernel.
drvBenchName :: MstgArg
drvBenchName = MLitArg (StringLit "74657374")

drvParseIdent :: MstgIdent
drvParseIdent =
  MstgIdent (Just "bench") (Just "BenchmarkHarness") "v"
    "parseParam" Nothing Nothing

drvRunIdent :: MstgIdent
drvRunIdent =
  MstgIdent (Just "bench") (Just "BenchmarkHarness") "v"
    "runBenchmark1" Nothing Nothing

drvIHash :: MstgIdent
drvIHash =
  MstgIdent (Just "ghc-prim") (Just "GHC.Internal.Types") "d"
    "I#" Nothing Nothing

drvWorkerIdent :: MstgIdent
drvWorkerIdent = MstgIdent (Just "test") (Just "T") "v" "worker" Nothing Nothing

drvPrepIdent :: MstgIdent
drvPrepIdent = MstgIdent (Just "test") (Just "T") "v" "prepare" Nothing Nothing

drvSeedIdent :: MstgIdent
drvSeedIdent = MstgIdent (Just "test") (Just "T") "v" "seed" Nothing Nothing

drvParamBinder :: MstgBinder
drvParamBinder = b "params" 80 [liftedR]

drvNIdent :: MstgIdent
drvNIdent = localIdent "n" 81

drvNBind :: MstgBind
drvNBind = MstgBind (b "n" 81 [liftedR])
  (MThunk (MApp drvParseIdent
    [ MVarArg (binderIdent drvParamBinder)
    , MLitArg (StringLit "6e")
    , MLitArg (NumberLit "int" "10")
    ]))

drvWorkerBind :: MstgBind
drvWorkerBind = MstgBind
  (MstgBinder drvWorkerIdent [liftedR] (Just False))
  (MClosure "reentrant" "current" [] [b "w" 82 [liftedR]]
    (MVar (localIdent "w" 82)) (Just [liftedR]) Nothing)

drvPrepBind :: MstgBind
drvPrepBind = MstgBind
  (MstgBinder drvPrepIdent [liftedR] (Just False))
  (MClosure "reentrant" "current" [] [drvParamBinder]
    (MLet False [drvNBind] (MVar drvSeedIdent))
    (Just [liftedR]) Nothing)

drvEntryBind :: MstgBind
drvEntryBind = MstgBind
  (MstgBinder mainIdent [liftedR] (Just False))
  (MClosure "reentrant" "current" [] []
    (MApp drvRunIdent [drvBenchName, MVarArg drvPrepIdent])
    (Just [liftedR]) Nothing)

drvDataCons :: [MstgDataCon]
drvDataCons =
  [ MstgDataCon drvIHash (tCon "Int") 0 1 (FieldReps [intR]) ]

drvTyCons :: [MstgTyCon]
drvTyCons = [ MstgTyCon (tCon "Int") [(drvIHash, 0)] ]

drvRegionBoxed :: MstgExpr
drvRegionBoxed = MApp drvWorkerIdent [MVarArg drvNIdent]

drvRegionHarness :: MstgExpr
drvRegionHarness = MApp
  (MstgIdent (Just "bench") (Just "BenchmarkHarness") "v" "leak" Nothing Nothing)
  [MVarArg drvNIdent]

drvRegionVoid :: MstgExpr
drvRegionVoid = MApp drvWorkerIdent
  [MVarArg (localIdent "void#" 84)]

drvRegionUnknown :: MstgExpr
drvRegionUnknown = MApp drvWorkerIdent
  [MVarArg (localIdent "z" 85)]

mkDrvModule :: String -> MstgExpr -> MstgModule
mkDrvModule name regionBody =
  MstgModule "test" name "wasmgc" "3.0" [] [] drvDataCons drvTyCons []
    [ MBindGroup False [drvEntryBind, drvPrepBind]
    , MBindGroup False [drvSeedBind regionBody]
    , MBindGroup False [drvWorkerBind]
    ]
  where
    drvSeedBind body = MstgBind
      (MstgBinder drvSeedIdent [liftedR] Nothing)
      (MClosure "reentrant" "current" [] [b "s" 83 [liftedR]]
        body (Just [liftedR]) Nothing)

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

runShape :: String -> [MstgBinder] -> MstgExpr -> Maybe MstgModule -> Int -> Int -> IO ()
runShape name params body declMod wantIf wantSet = do
  let base = mkModule name params body
      mod_ = case declMod of
        Nothing -> base
        Just dm -> base { mstgDataCons = mstgDataCons dm, mstgTyCons = mstgTyCons dm }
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
      putStrLn (name ++ "-census if=" ++ show nIf ++ " set=" ++ show nSet)
      check (name ++ "-if=" ++ show nIf) (nIf == wantIf)
      check (name ++ "-set=" ++ show nSet) (nSet == wantSet)
      case layoutClosureModule wasmGcProfile mod_ mainIdent of
        Left err -> do
          hPutStrLn stderr (name ++ " layout: " ++ err)
          exitFailure
        Right _ -> check (name ++ "-layout") True

topNames :: MstgModule -> [String]
topNames m =
  [ miName (binderIdent binder)
  | MBindGroup _ binds <- mstgItems m
  , MstgBind binder _ <- binds
  ]

groupCount :: MstgModule -> Int
groupCount = length . mstgItems

runFloatMstg :: String -> [MstgBinder] -> MstgExpr -> Int -> IO ()
runFloatMstg name params body growth = do
  let orig = mkModule name params body
      floated = optFloatClosures orig
  check (name ++ "-groups+" ++ show growth)
    (groupCount floated == groupCount orig + growth)
  putStrLn (name ++ "-tops: " ++ show (topNames floated))

runPos :: IO ()
runPos = do
  runShape "float-direct" oneParam floatDirectBody Nothing 0 0
  runFloatMstg "mstg-float-direct" oneParam floatDirectBody 1
  runShape "float-nested" oneParam floatNestedBody Nothing 0 0
  runFloatMstg "mstg-float-nested" oneParam floatNestedBody 2
  runShape "eq-direct" twoParams eqDirectBody
    (Just (mkEqModule "eq" eqDirectBody)) 9 14
  let eqMod = mkEqModule "eq-direct" eqDirectBody
      eqHelped = optBaseHelpers eqMod
  check "mstg-eq-groups+1" (groupCount eqHelped == groupCount eqMod + 1)
  check "mstg-eq-helper-name" ("waseqString" `elem` topNames eqHelped)
  let drvMod = mkDrvModule "drvbox" drvRegionBoxed
  case analyzePairedDriver drvMod "main" of
    Left err -> do
      hPutStrLn stderr ("drvbox refused: " ++ err)
      exitFailure
    Right spec -> do
      check "drvbox-analyzes" True
      check "drvbox-bench" (psBench spec == "test")
      check "drvbox-params" (psParams spec == [("n", 10)])
      check "drvbox-strparams" (psStrParams spec == [])
      check "drvbox-args" (psArgs spec == [IEParam "n"])
      case psKernelBind spec of
        MstgBind _ (MClosure _ _ _ kbinders kbody _ _) -> do
          check "drvbox-kernel-binder"
            (lookup drvNIdent
              [(binderIdent kb, binderReps kb) | kb <- kbinders]
              == Just [intR])
          check "drvbox-kernel-reboxes" (case kbody of
            MLet False _ _ -> True
            _ -> False)
        _ -> do
          hPutStrLn stderr "drvbox kernel is not a closure"
          exitFailure
      case analyzePairedDriver drvMod "main" of
        Right spec2 -> check "drvbox-deterministic" (spec2 == spec)
        Left err -> do
          hPutStrLn stderr ("drvbox reanalyze: " ++ err)
          exitFailure
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-float-higher" "cannot lift"
    (compileModule wasmGcProfile (mkModule "NegHigher" oneParam floatHigherBody) mainIdent)
  checkLeft "neg-float-partial" "cannot lift"
    (compileModule wasmGcProfile (mkModule "NegPartial" oneParam floatPartialBody) mainIdent)
  checkLeft "neg-float-rec" "cannot lift"
    (compileModule wasmGcProfile (mkModule "NegRec" oneParam floatRecBody) mainIdent)
  checkLeft "neg-float-multi" "cannot lift"
    (compileModule wasmGcProfile (mkModule "NegMulti" oneParam floatMultiBody) mainIdent)
  check "mstg-neg-float-count"
    (all (\\body -> groupCount (optFloatClosures (mkModule "n" oneParam body)) == 1)
      [floatHigherBody, floatPartialBody, floatRecBody, floatMultiBody])
  checkLeft "neg-eq-missing" "unknown function"
    (compileModule wasmGcProfile (mkModule "NegEqMissing" twoParams eqDirectBody) mainIdent)
  check "mstg-eq-missing-unchanged"
    (optBaseHelpers (mkModule "NegEqMissing" twoParams eqDirectBody)
      == mkModule "NegEqMissing" twoParams eqDirectBody)
  checkLeft "neg-eq-partial" "unknown function"
    (compileModule wasmGcProfile (mkEqModule "NegEqPartial" eqPartialBody) mainIdent)
  check "mstg-eq-partial-unchanged"
    (optBaseHelpers (mkEqModule "NegEqPartial" eqPartialBody)
      == mkEqModule "NegEqPartial" eqPartialBody)
  checkLeft "neg-drv-harness" "harness code leaks"
    (analyzePairedDriver (mkDrvModule "drvharness" drvRegionHarness) "main")
  checkLeft "neg-drv-void" "void value leaks"
    (analyzePairedDriver (mkDrvModule "drvvoid" drvRegionVoid) "main")
  checkLeft "neg-drv-unknown" "unresolved kernel reference"
    (analyzePairedDriver (mkDrvModule "drvunknown" drvRegionUnknown) "main")
  putStrLn "NEG-OK"

dumpShapes :: FilePath -> IO ()
dumpShapes dir = mapM_ dumpOne shapes
  where
    shapes =
      [ ("float-direct", oneParam, floatDirectBody, Nothing)
      , ("float-nested", oneParam, floatNestedBody, Nothing)
      , ("eq-direct", twoParams, eqDirectBody, Just (mkEqModule "eq" eqDirectBody))
      ]
    dumpOne (name, params, body, declMod) = do
      let base = mkModule name params body
          mod_ = case declMod of
            Nothing -> base
            Just dm -> base
              { mstgDataCons = mstgDataCons dm, mstgTyCons = mstgTyCons dm }
      case compileModule wasmGcProfile mod_ mainIdent of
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


REGPROBE = """\
module Main (main) where

import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcWasiDriver (analyzePairedDriver)

liftedR :: MstgRep
liftedR = MstgRep "lifted"

mainIdent :: MstgIdent
mainIdent = MstgIdent (Just "test") (Just "T") "v" "main" Nothing Nothing

b :: String -> Integer -> [MstgRep] -> MstgBinder
b name ord reps = MstgBinder (localIdent name ord) reps Nothing

mkModule :: String -> [MstgBinder] -> MstgExpr -> MstgModule
mkModule name params body =
  MstgModule "test" name "wasmgc" "3.0" [] [] [] [] []
    [MBindGroup False [entry]]
  where
    entry = MstgBind
      (MstgBinder mainIdent [liftedR] (Just False))
      (MClosure "reentrant" "current" [] params body (Just [liftedR]) Nothing)

floatDirectBody :: MstgExpr
floatDirectBody =
  MLet False [MstgBind (b "j" 60 [liftedR])
    (MClosure "reentrant" "current" [] [b "x" 61 [liftedR]]
      (MVar (localIdent "p" 40)) (Just [liftedR]) Nothing)]
    (MApp (localIdent "j" 60) [MVarArg (localIdent "p" 40)])

eqStringIdent :: MstgIdent
eqStringIdent =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Base") "v"
    "eqString" Nothing Nothing

drvParseIdent :: MstgIdent
drvParseIdent =
  MstgIdent (Just "bench") (Just "BenchmarkHarness") "v"
    "parseParam" Nothing Nothing

drvRunIdent :: MstgIdent
drvRunIdent =
  MstgIdent (Just "bench") (Just "BenchmarkHarness") "v"
    "runBenchmark1" Nothing Nothing

drvIHash :: MstgIdent
drvIHash =
  MstgIdent (Just "ghc-prim") (Just "GHC.Internal.Types") "d"
    "I#" Nothing Nothing

tCon :: String -> MstgIdent
tCon name = MstgIdent (Just "test") (Just "T") "t" name Nothing Nothing

drvWorkerIdent :: MstgIdent
drvWorkerIdent = MstgIdent (Just "test") (Just "T") "v" "worker" Nothing Nothing

drvPrepIdent :: MstgIdent
drvPrepIdent = MstgIdent (Just "test") (Just "T") "v" "prepare" Nothing Nothing

drvSeedIdent :: MstgIdent
drvSeedIdent = MstgIdent (Just "test") (Just "T") "v" "seed" Nothing Nothing

drvNIdent :: MstgIdent
drvNIdent = localIdent "n" 81

mkDrvModule :: MstgModule
mkDrvModule =
  MstgModule "test" "drvbox" "wasmgc" "3.0" [] []
    [MstgDataCon drvIHash (tCon "Int") 0 1 (FieldReps [MstgRep "int"])]
    [MstgTyCon (tCon "Int") [(drvIHash, 0)]] []
    [ MBindGroup False
        [ MstgBind
            (MstgBinder mainIdent [liftedR] (Just False))
            (MClosure "reentrant" "current" [] []
              (MApp drvRunIdent
                [ MLitArg (StringLit "74657374")
                , MVarArg drvPrepIdent
                ])
              (Just [liftedR]) Nothing)
        , MstgBind
            (MstgBinder drvPrepIdent [liftedR] (Just False))
            (MClosure "reentrant" "current" [] [b "params" 80 [liftedR]]
              (MLet False
                [ MstgBind (b "n" 81 [liftedR])
                    (MThunk (MApp drvParseIdent
                      [ MVarArg (localIdent "params" 80)
                      , MLitArg (StringLit "6e")
                      , MLitArg (NumberLit "int" "10")
                      ]))
                ]
                (MVar drvSeedIdent))
              (Just [liftedR]) Nothing)
        ]
    , MBindGroup False
        [ MstgBind
            (MstgBinder drvSeedIdent [liftedR] Nothing)
            (MClosure "reentrant" "current" [] [b "s" 83 [liftedR]]
              (MApp drvWorkerIdent [MVarArg drvNIdent])
              (Just [liftedR]) Nothing)
        ]
    , MBindGroup False
        [ MstgBind
            (MstgBinder drvWorkerIdent [liftedR] (Just False))
            (MClosure "reentrant" "current" [] [b "w" 82 [liftedR]]
              (MVar (localIdent "w" 82)) (Just [liftedR]) Nothing)
        ]
    ]

expectRefusal :: String -> String -> Either String a -> IO ()
expectRefusal label needle result = case result of
  Left err
    | "refuse-wasmgc:" `isInfixOf` err && needle `isInfixOf` err ->
        putStrLn (label ++ ": OK")
    | otherwise -> do
        hPutStrLn stderr (label ++ " WRONG REFUSAL: " ++ err)
        exitFailure
  Right _ -> do
    hPutStrLn stderr (label ++ ": UNEXPECTEDLY ACCEPTED")
    exitFailure

main :: IO ()
main = do
  expectRefusal "reg-float" "cannot lift"
    (compileModule wasmGcProfile
      (mkModule "RegFloat" [b "p" 40 [liftedR]] floatDirectBody) mainIdent)
  expectRefusal "reg-eq" "unknown function"
    (compileModule wasmGcProfile
      (mkModule "RegEq" [b "xs" 40 [liftedR], b "ys" 41 [liftedR]]
        (MApp eqStringIdent
          [MVarArg (localIdent "xs" 40), MVarArg (localIdent "ys" 41)]))
      mainIdent)
  expectRefusal "reg-drv" "unresolved kernel reference"
    (analyzePairedDriver mkDrvModule "main")
  putStrLn "REG-OK"
"""


def _build_probe(ghc: str, tmpdir: Path, source: str, name: str,
                 overlay: dict[str, str] | None = None) -> Path:
    src = tmpdir / f"{name}.hs"
    src.write_text(source, encoding="utf-8")
    objdir = tmpdir / f"obj-{name}"
    objdir.mkdir(exist_ok=True)
    binary = tmpdir / name.lower()
    incs = []
    if overlay:
        overdir = tmpdir / f"overlay-{name}"
        overdir.mkdir(exist_ok=True)
        for rel, text in overlay.items():
            target = overdir / Path(rel).name
            target.write_text(text, encoding="utf-8")
        incs.append(f"-i{overdir}")
    cmd = [ghc, "--make", "-j2", "-O0"]
    cc = shutil.which("clang") or shutil.which("cc")
    if cc and (shutil.which("gcc") is None or shutil.which("gcc") == "/usr/bin/gcc"):
        cmd += ["-pgmc", cc, "-pgma", cc, "-pgml", cc]
    for inc in incs + [f"-i{WASMGHC}", f"-i{ROOT / 'native-hs' / 'mstg'}",
                       f"-i{ROOT / 'native-hs' / 'jstg'}"]:
        cmd.append(inc)
    cmd += [str(src), "-outputdir", str(objdir), "-o", str(binary)]
    build = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280,
        cwd=str(ROOT), env=_sdk_env(),
    )
    if build.returncode != 0:
        raise AssertionError(
            f"probe {name} build failed:\n" + build.stdout + build.stderr)
    return binary


def _old_sources() -> dict[str, str]:
    """Pre-change bytes of both touched files (HEAD, same convention
    as the tier4-b4 triad's ``_pre_change_source``)."""
    overlay = {}
    for rel, marker in MARKERS:
        overlay[rel] = _pre_change_source(rel, marker)
    return overlay


def _fix_parent_and_rev(rel: str, marker: str) -> tuple[str | None, str]:
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P",
         "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    words = (log.stdout or "").strip().split()
    if len(words) >= 2:
        return words[1], words[0]
    return None, "HEAD"


def _new_code_chunks() -> str:
    """Added lines of the new lowering (fix diffs only, never the files)."""
    chunks = []
    for rel, marker in MARKERS:
        parent, rev = _fix_parent_and_rev(rel, marker)
        if parent is None:
            diff = subprocess.run(
                ["git", "diff", "HEAD", "--", rel],
                capture_output=True, text=True, timeout=120, cwd=str(ROOT),
            )
        else:
            diff = subprocess.run(
                ["git", "diff", parent, rev, "--", rel],
                capture_output=True, text=True, timeout=120, cwd=str(ROOT),
            )
        added = [
            line[1:] for line in (diff.stdout or "").splitlines()
            if line.startswith("+") and not line.startswith("+++")
        ]
        if not added:
            raise unittest.SkipTest(f"cannot materialize the {rel} diff")
        chunks.append("\n".join(added))
    return "\n".join(chunks)


def _dump_shapes(ghc: str, tmpdir: Path) -> Path:
    binary = _build_probe(ghc, tmpdir, PROBE, "Tier4ExpandProbe")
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

    def test_markers_absent_before_fix(self) -> None:
        for rel, marker in MARKERS:
            old = _pre_change_source(rel, marker)
            self.assertNotIn(marker, old)

    def test_markers_present_after_fix(self) -> None:
        for path, marker in (
            (EMITTER_SRC, "optFloatClosures"),
            (EMITTER_SRC, "optBaseHelpers"),
            (DRIVER_SRC, "materializeBoxed"),
        ):
            now = path.read_text(encoding="utf-8")
            self.assertIn(marker, now)
        self.assertIn("local closure captures locals (cannot lift)", EMITTER_SRC.read_text(encoding="utf-8"))

    def test_old_pipeline_refuses_new_shapes(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp), REGPROBE, "Tier4ExpandReg",
                                  overlay=_old_sources())
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "reg-float: OK",
                "reg-eq: OK",
                "reg-drv: OK",
                "REG-OK",
            ):
                self.assertIn(line, run.stdout)


class PositiveBehaviorTest(unittest.TestCase):
    def test_probe_pos_passes(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp), PROBE, "Tier4ExpandProbe")
            run = subprocess.run(
                [str(binary), "pos"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertIn("POS-OK", run.stdout)

    def test_float_shapes_verify(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp), PROBE, "Tier4ExpandProbe")
            run = subprocess.run(
                [str(binary), "pos"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "float-direct-compiles: OK",
                "float-direct-verifies: OK",
                "float-direct-deterministic: OK",
                "float-direct-layout: OK",
                "mstg-float-direct-groups+1: OK",
                "float-nested-compiles: OK",
                "float-nested-verifies: OK",
                "float-nested-deterministic: OK",
                "float-nested-layout: OK",
                "mstg-float-nested-groups+2: OK",
                "POS-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_eq_shape_verifies(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp), PROBE, "Tier4ExpandProbe")
            run = subprocess.run(
                [str(binary), "pos"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "eq-direct-compiles: OK",
                "eq-direct-verifies: OK",
                "eq-direct-deterministic: OK",
                "eq-direct-layout: OK",
                "mstg-eq-groups+1: OK",
                "mstg-eq-helper-name: OK",
                "POS-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_driver_boxed_spec(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp), PROBE, "Tier4ExpandProbe")
            run = subprocess.run(
                [str(binary), "pos"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "drvbox-analyzes: OK",
                "drvbox-bench: OK",
                "drvbox-params: OK",
                "drvbox-strparams: OK",
                "drvbox-args: OK",
                "drvbox-kernel-binder: OK",
                "drvbox-kernel-reboxes: OK",
                "drvbox-deterministic: OK",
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
            proc = _typecheck(ghc, list(TOUCHED), objdir)
            self.assertEqual(
                proc.returncode, 0,
                "touched modules not -Wall -Werror clean:\n"
                + proc.stdout + proc.stderr,
            )

    def test_note_cross_references_resolve(self) -> None:
        for path, title in NOTES:
            text = path.read_text(encoding="utf-8")
            # A definition is the bare GHC Note header line; wrapped
            # continuation lines of "(See Note ...)" references share the
            # "-- Note [Title]" prefix but carry a trailing ").", so an
            # exact-line match keeps the count honest.
            defs = [line for line in text.splitlines()
                    if line == f"-- Note [{title}]"]
            self.assertEqual(
                len(defs), 1,
                msg="Note [%s] must be defined exactly once in %s"
                    % (title, path.name))
            self.assertGreater(
                text.count(title) - len(defs), 0,
                msg="%s must reference the new Note" % path.name)

    def test_pass_ordering_pinned(self) -> None:
        lower = EMITTER_SRC.read_text(encoding="utf-8")
        self.assertIn(
            "optKnownCon (optKnownLit (optCopyProp (optDeadLet "
            "(optFloatClosures (optBaseHelpers (normalizeModuleForWasmGc mod_))))))",
            lower,
            msg="base helpers must run innermost and closure floating "
                "before dead-let elimination so downstream passes observe "
                "closed locals")

    def test_no_benchmark_special_casing(self) -> None:
        chunk = _new_code_chunks()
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
            binary = _build_probe(ghc, Path(tmp), PROBE, "Tier4ExpandProbe")
            run = subprocess.run(
                [str(binary), "neg"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "neg-float-higher: OK",
                "neg-float-partial: OK",
                "neg-float-rec: OK",
                "neg-float-multi: OK",
                "mstg-neg-float-count: OK",
                "neg-eq-missing: OK",
                "mstg-eq-missing-unchanged: OK",
                "neg-eq-partial: OK",
                "mstg-eq-partial-unchanged: OK",
                "neg-drv-harness: OK",
                "neg-drv-void: OK",
                "neg-drv-unknown: OK",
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
                len(dumped), 3,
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



