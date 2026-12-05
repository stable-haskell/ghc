#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-stm-async-b2 triad (INV-QUAL-007): sequential STM/async lowering.

Defect (two load-bearing gaps left by the uncommitted STM landing this
slice resumes):

* The landing registered the real GHC 9.14 mutable-cell spellings
  (``newMutVar#``/``readMutVar#``/``writeMutVar#``, ``newMVar#`` /
  ``newEmptyMVar#`` / ``takeMVar#`` / ``putMVar#`` / ``readMVar#`` /
  ``isEmptyMVar#``, ``newTVar#`` / ``readTVar#`` / ``readTVarIO#`` /
  ``writeTVar#``), the action primops (``atomically#``,
  ``maskAsyncExceptions#``, ``unmaskAsyncExceptions#``,
  ``maskUninterruptible#``), the mask-state global
  (``getMaskingState#``), the dual-lane quotient/remainder pair
  (``quotRemInt#`` / ``quotRemWord#``), the fail-closed concurrency
  gap table (``fork#`` / ``catch#`` / ``orElse#`` / ...), and the
  integer-array atomic arities/sorts -- but three
  ``See Note [Sequential integer-array atomics in WasmGC]`` references
  pointed at a Note that was never written (mechanical
  ``lint_ghc_quality.py`` rule 4: dangling), and the cell/atomics rows
  had no lowering behind them.
* Worse, capturing action closures could never compile: the float
  fired (dropping the local binding) but the call-site rewrite used
  the path shadow, which always contains the captures' own enclosing
  bindings, so ``rwActionArgs``/``rwTarget`` refused every capturing
  use and lowering died with ``unbound function``. The fix starts the
  float rewrite shadow empty (the use scan already verifies uses
  against exactly the binders strictly between binding and use), so
  only genuinely shadowing binders block a rewrite.

The fixed tree lowers cells onto the shared ``$SyncCell`` struct, runs
actions once by direct call (mask primops save/set/restore the
module-global mask), traps ``retry#`` (would-block), refuses the
no-thread/no-value family with dedicated messages, keeps integer-array
atomics fail-closed (arities/sorts registered, no lowering lane), and
documents the cell-capture boundary (a capture binder declares
``"unlifted"`` while the use site holds ``$SyncCell`` and no spelling
denotes a cell parameter, so cell captures fail closed at
``argument sort disagrees``; cell-carrying work stays
intra-procedural).

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces the STM markers, resolved dynamically via
  ``git log --reverse --format=%P -S <marker>``; ``HEAD`` while
  uncommitted) has no STM markers, no STM primop rows, and no
  ``concurrencyGap`` table -- unknown primops fail with the generic
  ``unsupported primop: <name>`` vocabulary. The runtime reproducers
  are the probe shapes below: pre-fix ``mutvar-roundtrip`` refuses
  with ``refuse-wasmgc: unsupported primop: newMutVar#`` and
  ``neg-fork`` refuses with the generic ``unsupported primop: fork#``
  instead of the dedicated ``needs threads`` message (both observed by
  building the identical probe against the pre-fix tree; the suite
  pins the vocabulary shift at source level so the check stays fast
  and cherry-pick safe). Post-fix the shapes compile and execute with
  exact sim values.
* positive (+): a probe through the REAL pipeline
  (``compileModule`` + ``emitAndVerify`` + determinism +
  ``layoutClosureModule`` + ``WasmGcSimOracle`` execution) compiles
  the MutVar roundtrip (write 42, read back: ``[42]``), the MVar
  put/take/put/isEmpty protocol (full again: ``[0]``), the TVar
  roundtrip (``[42]``), the closed-action ``atomically#`` call-through
  (``[7]``), the mask save/set/restore around a lifted capture
  (``0*100 + 41*10 + 0 = [410]``), and the dual-lane ``quotRemInt#``
  (``14*10 + 2 = [142]``), keeping every shape deterministic,
  verifier-clean, and step-counted; both touched modules stay
  ``-Wall -Werror`` clean; every new ``Note`` is defined exactly once
  with resolving cross-references; the float pass keeps its position
  innermost in the ``compileWith`` chain; and the new code names no
  benchmark kernel (INV-QUAL-006).
* negative (-): ``fork#``/``catch#``/``orElse#`` (gap table),
  a non-function ``atomically#`` target, a ``getMaskingState#`` arity
  violation, an unboxed cell value, ``atomicReadIntArray#`` (no lane),
  a cell-capturing action (no cell spelling), and ``sameMVar#``
  (no reference equality) all fail closed with ``refuse-wasmgc:``
  plus the dedicated needle -- never a crash, never a success.

External validation: the probe's ``dump`` mode writes one ``.wasm``
per compiled shape through the real binary writer; when
``wasm-tools`` or ``wasmtime`` is on ``PATH`` (and GHC is available
to build the probe) every dumped module must validate
(``wasm-tools validate``) and precompile (``wasmtime compile``).
Neither tool is on PATH on the reference host, so that leg skips
there; the in-probe structural verifier and sim execution always run.

INV-TEST-004: the fixtures are minimal compiler-behavior probes
mirroring ``StgToMstg`` output shapes (nullary applications as
``MVar`` per ``StgApp`` with no args, erased trailing state tokens,
``"unlifted"`` cell binders, single-binding nonrecursive lets),
not benchmark kernels; no benchmark, workload, or library symbol
is matched.

Follow-up (P0 canonical linked-length): this slice emitted the shared
``$SyncCell`` struct into EVERY module's leading type group, costing
pure programs 7 dead bytes (canonical ``tailsum100000`` linked length
230 vs the pinned golden 223; see the tier-8 triad's canonical leg).
The follow-up fix emits ``$SyncCell`` exactly when the module uses
the synchronisation lane (``usesSyncCells`` over
``syncCellPrimops``), restoring the golden without touching any
lowering, refusal, or sorting behavior.

Follow-up triad layout (INV-QUAL-007):

* regression: the canonical ``regression/linked-length`` golden
  (``goldenE2eLinkedLen = 223``, still pinned in
  ``WasmGcCanonicalE2eCheck.hs``) failed first with 230 and passes
  after the fix; the tier-8 triad's canonical gate observes it
  (red-to-green, not weakened per INV-TEST-003).
* positive (+): the probe's new ``synccell`` mode compiles the
  lane-using ``mutvar-roundtrip`` shape (cell subtype present at the
  documented index, bytes still verify) and the pure
  ``quotrem-dual`` shape (no cell subtype, bytes still verify).
  Source pins keep ``usesSyncCells``/``syncCellPrimops`` present with
  the gate applied in ``buildTypeEnv`` and the structural guard in
  ``idxToRawMap``.
* negative (-): the predicate is exactly the 19 compiling lane
  spellings -- every refused lane spelling (``fork#``,
  ``catch#``, ``orElse#``, ``catchSTM#``, ``raiseIO#``,
  ``sameMVar#``, ``sameMutVar#``) stays outside it, so refused
  programs keep refusing downstream exactly as before (the existing
  ``NEG_LINES`` legs keep passing unchanged).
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
AST_SRC = WASMGHC / "WasmGcAst.hs"

MARKERS = (
    "Sequential synchronisation cells in WasmGC",
    "Action closures through state primops in WasmGC",
    "Masking state in WasmGC",
    "Sequential integer-array atomics in WasmGC",
    "Standard output in WasmGC",
)

STM_PRIMOP_ROWS = (
    '"newMutVar#"',
    '"readMutVar#"',
    '"takeMVar#"',
    '"putMVar#"',
    '"newTVar#"',
    '"atomically#"',
    '"maskAsyncExceptions#"',
    '"getMaskingState#"',
    '"quotRemInt#"',
    '"readIntArray#"',
)

GAP_NEEDLES = (
    'fork# needs threads (unsupported)',
    'catch# needs exception values (unsupported)',
    'orElse# needs retry delivery (unsupported)',
    'sameMVar# needs reference equality (unsupported)',
)

# Benchmark/workload spellings that must never appear in the new
# lowering (INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_NAMES = (
    "fib", "tak", "collatz", "nqueens", "queens", "sieve", "bernoulli",
    "primes", "digits", "integrate", "rbTree", "thunkSieve", "wheeldiff",
)

PACKAGES = [
    "base", "bytestring", "containers", "directory", "filepath",
    "process",
]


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
    of MARKER under REL (the fix commit that introduces the marker),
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
import MstgToWasmGc (compileModule)
import WasmGcAst (CompositeType (..), FieldType (..), HeapType (..), RefType (..), StorageType (..), SubType (..), ValType (..), WasmModule (..), flattenTypes)
import WasmGcClosureLayout (emitAndVerify, layoutClosureModule)
import WasmGcSimOracle (SimOutcome (..), SimStats (..), runWasmModule)

intR :: MstgRep
intR = MstgRep "int"

liftedR :: MstgRep
liftedR = MstgRep "lifted"

unliftedR :: MstgRep
unliftedR = MstgRep "unlifted"

funR :: MstgRep
funR = MstgRep "fun"

gV :: String -> String -> MstgIdent
gV mod_ name = MstgIdent (Just "tstm") (Just mod_) "v" name Nothing Nothing

gC :: String -> String -> MstgIdent
gC mod_ name = MstgIdent (Just "tstm") (Just mod_) "d" name Nothing Nothing

gT :: String -> String -> MstgIdent
gT mod_ name = MstgIdent (Just "tstm") (Just mod_) "t" name Nothing Nothing

lI :: String -> Integer -> MstgBinder
lI name ord = MstgBinder (localIdent name ord) [intR] Nothing

lL :: String -> Integer -> MstgBinder
lL name ord = MstgBinder (localIdent name ord) [liftedR] Nothing

lU :: String -> Integer -> MstgBinder
lU name ord = MstgBinder (localIdent name ord) [unliftedR] Nothing

lF :: String -> Integer -> MstgBinder
lF name ord = MstgBinder (localIdent name ord) [funR] Nothing

voidB :: String -> Integer -> MstgBinder
voidB name ord = MstgBinder (localIdent name ord) [] Nothing

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

var :: MstgIdent -> MstgArg
var = MVarArg

nullTok :: MstgArg
nullTok = MLitArg NullAddrLit

iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

xop :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
xop op args reps = MOp (MPrimOp op) args reps Nothing

mlet :: MstgBinder -> MstgRhs -> MstgExpr -> MstgExpr
mlet b rhs body = MLet False [MstgBind b rhs] body

caseInt :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
caseInt scrut b alts = MCase scrut b (MPrimAlt intR) alts

defAlt :: [MstgBinder] -> MstgExpr -> MstgAlt
defAlt binders body = MstgAlt MDefaultAlt binders body

mkModule :: String -> [MstgDataCon] -> [MstgTyCon] -> [MstgItem] -> MstgModule
mkModule name cons tys items =
  MstgModule "tstm" name "wasmgc" "3.0" [] [] cons tys [] items

topFn :: String -> String -> [MstgBinder] -> MstgExpr -> MstgBind
topFn mod_ name params body =
  MstgBind
    (MstgBinder (gV mod_ name) [intR] Nothing)
    (MClosure "updatable" "dont-care" [] params body Nothing Nothing)

unbox :: MstgIdent -> MstgIdent -> MstgExpr -> MstgExpr
unbox boxTy boxCon e =
  MCase
    e
    (MstgBinder (localIdent "ub" 90) [liftedR] Nothing)
    (MAlgAlt boxTy)
    [MstgAlt (MDataAlt boxCon) [lI "v" 91] (MVar (localIdent "v" 91))]

boxDecls :: String -> ([MstgDataCon], [MstgTyCon], MstgIdent, MstgIdent)
boxDecls mod_ =
  ( [MstgDataCon boxCon boxTy 1 1 (FieldReps [intR])]
  , [MstgTyCon boxTy [(boxCon, 1)]]
  , boxTy
  , boxCon
  )
  where
    boxCon = gC mod_ "Box"
    boxTy = gT mod_ "Box"

s1 :: (String, MstgModule, MstgIdent, [Integer])
s1 = ("mutvar-roundtrip", mkModule mod_ cons tys [fnItem mainBind], gV mod_ "main", [42])
  where
    mod_ = "Cell"
    (cons, tys, boxTy, boxCon) = boxDecls mod_
    mainBind =
      topFn mod_ "main" [] $
        mlet (lL "bx1" 1) (MConRhs "current" boxCon [num 41] Nothing) $
          mlet (lU "c" 2) (MThunk (xop "newMutVar#" [var (localIdent "bx1" 1)] [unliftedR])) $
            mlet (lL "bx2" 3) (MConRhs "current" boxCon [num 42] Nothing) $
              caseInt
                (xop "writeMutVar#" [var (localIdent "c" 2), var (localIdent "bx2" 3)] [intR])
                (lI "w" 4)
                [defAlt [] (unbox boxTy boxCon (xop "readMutVar#" [var (localIdent "c" 2)] [liftedR]))]
    fnItem b = MBindGroup False [b]

s2 :: (String, MstgModule, MstgIdent, [Integer])
s2 = ("mvar-seq", mkModule mod_ cons tys [fnItem mainBind], gV mod_ "main", [0])
  where
    mod_ = "MV"
    nilCon = gC mod_ "Nil"
    consCon = gC mod_ "Cons"
    listTy = gT mod_ "Ls"
    cons =
      [ MstgDataCon nilCon listTy 1 0 (FieldReps [])
      , MstgDataCon consCon listTy 2 2 (FieldReps [liftedR, liftedR])
      ]
    tys = [MstgTyCon listTy [(nilCon, 1), (consCon, 2)]]
    mainBind =
      topFn mod_ "main" [] $
        mlet (lL "nil" 1) (MConRhs "current" nilCon [] Nothing) $
          mlet (lU "c" 2) (MThunk (xop "newEmptyMVar#" [] [unliftedR])) $
            caseInt
              (xop "putMVar#" [var (localIdent "c" 2), var (localIdent "nil" 1)] [intR])
              (lI "w1" 3)
              [ defAlt [] $
                  mlet (lL "taken" 4) (MThunk (xop "takeMVar#" [var (localIdent "c" 2)] [liftedR])) $
                    caseInt
                      (xop "putMVar#" [var (localIdent "c" 2), var (localIdent "taken" 4)] [intR])
                      (lI "w2" 5)
                      [defAlt [] (xop "isEmptyMVar#" [var (localIdent "c" 2)] [intR])]
              ]
    fnItem b = MBindGroup False [b]

s3 :: (String, MstgModule, MstgIdent, [Integer])
s3 = ("tvar-roundtrip", mkModule mod_ cons tys [fnItem mainBind], gV mod_ "main", [42])
  where
    mod_ = "TV"
    (cons, tys, boxTy, boxCon) = boxDecls mod_
    mainBind =
      topFn mod_ "main" [] $
        mlet (lL "bx1" 1) (MConRhs "current" boxCon [num 41] Nothing) $
          mlet (lU "tv" 2) (MThunk (xop "newTVar#" [var (localIdent "bx1" 1)] [unliftedR])) $
            mlet (lL "bx2" 3) (MConRhs "current" boxCon [num 42] Nothing) $
              caseInt
                (xop "writeTVar#" [var (localIdent "tv" 2), var (localIdent "bx2" 3)] [intR])
                (lI "w" 4)
                [defAlt [] (unbox boxTy boxCon (xop "readTVar#" [var (localIdent "tv" 2)] [liftedR]))]
    fnItem b = MBindGroup False [b]

s3b :: (String, MstgModule, MstgIdent, [Integer])
s3b = ("atomically-pure", mkModule mod_ cons tys [fnItem mainBind], gV mod_ "main", [7])
  where
    mod_ = "TA"
    (cons, tys, boxTy, boxCon) = boxDecls mod_
    actIdent = localIdent "act" 6
    mainBind =
      topFn mod_ "main" [] $
        mlet
          (lF "act" 6)
          ( MClosure
              "updatable"
              "dont-care"
              []
              [voidB "st" 5]
              (MCon boxCon [num 7])
              Nothing
              Nothing
          )
          (unbox boxTy boxCon (xop "atomically#" [var actIdent, nullTok] [liftedR]))
    fnItem b = MBindGroup False [b]

s4 :: (String, MstgModule, MstgIdent, [Integer])
s4 = ("mask-state", mkModule mod_ cons tys [fnItem mainBind], gV mod_ "main", [410])
  where
    mod_ = "MK"
    (cons, tys, boxTy, boxCon) = boxDecls mod_
    actIdent = localIdent "act" 6
    capIdent = localIdent "cap" 11
    actBody =
      caseInt
        (xop "getMaskingState#" [] [intR])
        (lI "s" 7)
        [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar capIdent)
        , defAlt [] (MCon boxCon [var (localIdent "s" 7)])
        ]
    mainBind =
      topFn mod_ "main" [] $
        caseInt
          (xop "getMaskingState#" [] [intR])
          (lI "a" 1)
          [ defAlt [] $
              mlet (lL "cap" 11) (MConRhs "current" boxCon [num 41] Nothing) $
              mlet
                (lF "act" 6)
                (MClosure "updatable" "dont-care" [] [voidB "st" 5] actBody Nothing Nothing)
                ( MCase
                    (xop "maskAsyncExceptions#" [var actIdent, nullTok] [liftedR])
                    (MstgBinder (localIdent "um" 92) [liftedR] Nothing)
                    (MAlgAlt boxTy)
                    [ MstgAlt
                        (MDataAlt boxCon)
                        [lI "m" 2]
                        ( caseInt
                            (xop "getMaskingState#" [] [intR])
                            (lI "f" 3)
                            [ defAlt [] $
                                mlet (lI "t1" 8) (MThunk (iop "*#" [var (localIdent "a" 1), num 100])) $
                                  mlet (lI "t2" 9) (MThunk (iop "*#" [var (localIdent "m" 2), num 10])) $
                                    mlet (lI "t3" 10) (MThunk (iop "+#" [var (localIdent "t1" 8), var (localIdent "t2" 9)])) $
                                      iop "+#" [var (localIdent "t3" 10), var (localIdent "f" 3)]
                            ]
                        )
                    ]
                )
          ]
    fnItem b = MBindGroup False [b]

s5 :: (String, MstgModule, MstgIdent, [Integer])
s5 = ("quotrem-dual", mkModule mod_ cons tys [fnItem mainBind], gV mod_ "main", [142])
  where
    mod_ = "QR"
    pairCon = gC mod_ "Pair"
    pairTy = gT mod_ "Pair"
    cons = [MstgDataCon pairCon pairTy 1 2 (FieldReps [intR, intR])]
    tys = [MstgTyCon pairTy [(pairCon, 1)]]
    mainBind =
      topFn mod_ "main" [] $
        MCase
          (MOp (MPrimOp "quotRemInt#") [num 100, num 7] [intR, intR] Nothing)
          (lI "b" 11)
          (MMultiAlt 2)
          [ MstgAlt
              (MDataAlt pairCon)
              [lI "q" 12, lI "r" 13]
              ( mlet (lI "p1" 17) (MThunk (iop "*#" [var (localIdent "q" 12), num 10])) $
                  mlet (lI "p2" 18) (MThunk (iop "+#" [var (localIdent "p1" 17), var (localIdent "r" 13)])) $
                    MVar (localIdent "p2" 18)
              )
          ]
    fnItem b = MBindGroup False [b]

posShapes :: [(String, MstgModule, MstgIdent, [Integer])]
posShapes = [s1, s2, s3, s3b, s4, s5]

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

runShape :: (String, MstgModule, MstgIdent, [Integer]) -> IO ()
runShape (name, mod_, entry, want) = do
  let compileResult = compileModule wasmGcProfile mod_ entry
  case compileResult of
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
      case compileModule wasmGcProfile mod_ entry of
        Left err -> do
          hPutStrLn stderr (name ++ " relower: " ++ err)
          exitFailure
        Right wmod2 ->
          check (name ++ "-deterministic") (wmod2 == wmod)
      case layoutClosureModule wasmGcProfile mod_ entry of
        Left err -> do
          hPutStrLn stderr (name ++ " layout: " ++ err)
          exitFailure
        Right _ -> check (name ++ "-layout") True
      case runWasmModule wmod [] of
        Left err -> do
          hPutStrLn stderr (name ++ " sim: " ++ err)
          exitFailure
        Right out -> do
          check (name ++ "-values=" ++ show want) (outValues out == want)
          check (name ++ "-steps>0") (statSteps (outStats out) > 0)

runPos :: IO ()
runPos = do
  mapM_ runShape posShapes
  putStrLn "POS-OK"

-- See Note [Sequential synchronisation cells in WasmGC] in
-- 'MstgToWasmGc': the shared cell struct shape (a mutable @(ref null
-- $Closure)@ value slot plus a mutable @i64@ live flag, final with
-- no supers). User tycon bases are never final and constructors
-- always carry a supertype, so the shape test is exact.
isSyncCellSub :: SubType -> Bool
isSyncCellSub s = case s of
  SubType True [] (CT_Struct [slot, flag]) ->
    slot == FieldType True (ST_Val (VT_Ref (RefType True (HT_Var 0))))
      && flag == FieldType True (ST_Val VT_I64)
  _ -> False

hasSyncCell :: WasmModule -> Bool
hasSyncCell wmod = any isSyncCellSub (flattenTypes (wmTypes wmod))

runSyncCell :: IO ()
runSyncCell = do
  let (_, cellMod, cellEntry, _) = s1
  case compileModule wasmGcProfile cellMod cellEntry of
    Left err -> do
      hPutStrLn stderr ("synccell-sync refused: " ++ err)
      exitFailure
    Right wmod -> do
      check "synccell-sync-present" (hasSyncCell wmod)
      case emitAndVerify wmod of
        Left err -> do
          hPutStrLn stderr ("synccell-sync verify: " ++ err)
          exitFailure
        Right _ -> check "synccell-sync-verifies" True
  let (_, pureMod, pureEntry, _) = s5
  case compileModule wasmGcProfile pureMod pureEntry of
    Left err -> do
      hPutStrLn stderr ("synccell-pure refused: " ++ err)
      exitFailure
    Right wmod -> do
      check "synccell-pure-omitted" (not (hasSyncCell wmod))
      case emitAndVerify wmod of
        Left err -> do
          hPutStrLn stderr ("synccell-pure verify: " ++ err)
          exitFailure
        Right _ -> check "synccell-pure-verifies" True
  putStrLn "SYNCCELL-OK"

negShape :: String -> String -> MstgModule -> MstgIdent -> IO ()
negShape name needle mod_ entry =
  checkLeft
    name
    needle
    (compileModule wasmGcProfile mod_ entry :: Either String WasmModule)

runNeg :: IO ()
runNeg = do
  negShape
    "neg-fork"
    "needs threads"
    (mkModule "NF" [] [] [fnItem (topFn "NF" "main" [] (xop "fork#" [num 0] [intR]))])
    (gV "NF" "main")
  negShape
    "neg-catch"
    "needs exception values"
    (mkModule "NC" [] [] [fnItem (topFn "NC" "main" [] (xop "catch#" [num 0] [intR]))])
    (gV "NC" "main")
  negShape
    "neg-orelse"
    "needs retry delivery"
    (mkModule "NO" [] [] [fnItem (topFn "NO" "main" [] (xop "orElse#" [num 0] [intR]))])
    (gV "NO" "main")
  negShape
    "neg-atomically-nonfun"
    "needs a function argument"
    (mkModule "NA" [] [] [fnItem (topFn "NA" "main" [] (xop "atomically#" [num 0, nullTok] [liftedR]))])
    (gV "NA" "main")
  negShape
    "neg-maskstate-arity"
    "primop arity disagrees"
    (mkModule "NM" [] [] [fnItem (topFn "NM" "main" [] (xop "getMaskingState#" [num 0] [intR]))])
    (gV "NM" "main")
  negShape
    "neg-unboxed-cell"
    "refuse-wasmgc:"
    ( mkModule
        "NU"
        []
        []
        [ fnItem $
            topFn "NU" "main" [] $
              mlet (lU "c" 1) (MThunk (xop "newMutVar#" [num 5] [unliftedR])) $
                xop "readMutVar#" [var (localIdent "c" 1)] [liftedR]
        ]
    )
    (gV "NU" "main")
  negShape
    "neg-intarray"
    "unsupported primop"
    ( mkModule
        "NI"
        []
        []
        [ fnItem $
            topFn "NI" "main" [] $
              mlet (MstgBinder (localIdent "arr" 1) [MstgRep "ref:ByteArr"] Nothing) (MThunk (xop "newByteArray#" [num 16] [MstgRep "ref:ByteArr"])) $
                xop "atomicReadIntArray#" [var (localIdent "arr" 1), num 0] [intR]
        ]
    )
    (gV "NI" "main")
  negShape
    "neg-cell-capture"
    "argument sort disagrees"
    ( mkModule
        "NX"
        []
        []
        [ fnItem $
            topFn "NX" "main" [] $
              mlet (lU "tv" 1) (MThunk (xop "newEmptyMVar#" [] [unliftedR])) $
                mlet
                  (lF "act" 3)
                  ( MClosure
                      "updatable"
                      "dont-care"
                      []
                      [voidB "st" 4]
                      (xop "readMVar#" [var (localIdent "tv" 1)] [liftedR])
                      Nothing
                      Nothing
                  )
                  (xop "atomically#" [var (localIdent "act" 3), nullTok] [liftedR])
        ]
    )
    (gV "NX" "main")
  negShape
    "neg-samemvar"
    "needs reference equality"
    ( mkModule
        "NS"
        []
        []
        [ fnItem $
            topFn "NS" "main" [] $
              mlet (lU "c" 1) (MThunk (xop "newEmptyMVar#" [] [unliftedR])) $
                xop "sameMVar#" [var (localIdent "c" 1), var (localIdent "c" 1)] [intR]
        ]
    )
    (gV "NS" "main")
  putStrLn "NEG-OK"
  where
    fnItem b = MBindGroup False [b]

dumpShapes :: FilePath -> IO ()
dumpShapes dir = mapM_ dumpOne posShapes
  where
    dumpOne (name, mod_, entry, _want) =
      case compileModule wasmGcProfile mod_ entry of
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
    ["synccell"] -> runSyncCell
    ["dump", dir] -> dumpShapes dir
    _ -> do
      hPutStrLn stderr "probe needs one mode argument (pos | neg | synccell | dump DIR)"
      exitFailure
"""

def _build_probe(ghc: str, tmpdir: Path) -> Path:
    src = tmpdir / "StmAsyncB2Probe.hs"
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


def _fix_parent_and_rev(marker: str) -> tuple[str | None, str]:
    """(parent, rev) of the oldest commit changing the MARKER count.

    Returns (None, "HEAD") while the fix is still uncommitted.
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P",
         "-S", marker, "--", str(LOWER_SRC.relative_to(ROOT))],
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
    parent, rev = _fix_parent_and_rev(MARKERS[0])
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

    def test_stm_markers_absent_before_fix(self) -> None:
        rel = str(LOWER_SRC.relative_to(ROOT))
        for marker in MARKERS:
            old = _pre_change_source(rel, marker)
            self.assertNotIn(
                marker, old,
                msg=f"marker present before fix: {marker}")

    def test_fixup_comment_absent_before_fix(self) -> None:
        rel = str(LOWER_SRC.relative_to(ROOT))
        old = _pre_change_source(rel, "rewrite shadow starts empty")
        self.assertNotIn("rewrite shadow starts empty", old)

    def test_stm_primop_rows_absent_before_fix(self) -> None:
        rel = str(LOWER_SRC.relative_to(ROOT))
        old = _pre_change_source(rel, MARKERS[0])
        for row in STM_PRIMOP_ROWS:
            self.assertNotIn(
                row, old, msg=f"primop row present before fix: {row}")

    def test_gap_table_absent_before_fix(self) -> None:
        rel = str(LOWER_SRC.relative_to(ROOT))
        old = _pre_change_source(rel, MARKERS[0])
        self.assertNotIn("concurrencyGap", old)
        self.assertNotIn("needs threads (unsupported)", old)
        # The generic refusal vocabulary the shapes hit pre-fix.
        self.assertIn("unsupported primop: ", old)

    def test_stm_markers_present_after_fix(self) -> None:
        now = LOWER_SRC.read_text(encoding="utf-8")
        for marker in MARKERS:
            self.assertIn(marker, now)
            defs = sum(
                1 for line in now.splitlines()
                if line == f"-- Note [{marker}]")
            self.assertEqual(
                defs, 1,
                msg=f"Note [{marker}] must be defined exactly once")
        # The concurrency gap table and the float rewrite fix land.
        for needle in GAP_NEEDLES:
            self.assertIn(needle, now)
        self.assertIn("rewrite shadow starts empty", now)
        self.assertIn("cbodyRw = rwExpr env1 Set.empty cbody", now)
        self.assertIn("restRw = rwExpr env1 Set.empty body", now)


POS_LINES = (
    "mutvar-roundtrip-compiles: OK",
    "mutvar-roundtrip-verifies: OK",
    "mutvar-roundtrip-deterministic: OK",
    "mutvar-roundtrip-layout: OK",
    "mutvar-roundtrip-values=[42]: OK",
    "mutvar-roundtrip-steps>0: OK",
    "mvar-seq-compiles: OK",
    "mvar-seq-verifies: OK",
    "mvar-seq-deterministic: OK",
    "mvar-seq-layout: OK",
    "mvar-seq-values=[0]: OK",
    "mvar-seq-steps>0: OK",
    "tvar-roundtrip-compiles: OK",
    "tvar-roundtrip-verifies: OK",
    "tvar-roundtrip-deterministic: OK",
    "tvar-roundtrip-layout: OK",
    "tvar-roundtrip-values=[42]: OK",
    "tvar-roundtrip-steps>0: OK",
    "atomically-pure-compiles: OK",
    "atomically-pure-verifies: OK",
    "atomically-pure-deterministic: OK",
    "atomically-pure-layout: OK",
    "atomically-pure-values=[7]: OK",
    "atomically-pure-steps>0: OK",
    "mask-state-compiles: OK",
    "mask-state-verifies: OK",
    "mask-state-deterministic: OK",
    "mask-state-layout: OK",
    "mask-state-values=[410]: OK",
    "mask-state-steps>0: OK",
    "quotrem-dual-compiles: OK",
    "quotrem-dual-verifies: OK",
    "quotrem-dual-deterministic: OK",
    "quotrem-dual-layout: OK",
    "quotrem-dual-values=[142]: OK",
    "quotrem-dual-steps>0: OK",
    "POS-OK",
)

NEG_LINES = (
    "neg-fork: OK",
    "neg-catch: OK",
    "neg-orelse: OK",
    "neg-atomically-nonfun: OK",
    "neg-maskstate-arity: OK",
    "neg-unboxed-cell: OK",
    "neg-intarray: OK",
    "neg-cell-capture: OK",
    "neg-samemvar: OK",
    "NEG-OK",
)

SYNCCELL_LINES = (
    "synccell-sync-present: OK",
    "synccell-sync-verifies: OK",
    "synccell-pure-omitted: OK",
    "synccell-pure-verifies: OK",
    "SYNCCELL-OK",
)

#: Exact compiling synchronisation-lane spelling set pinned by the
#: follow-up fix (``syncCellPrimops`` in ``MstgToWasmGc``). Lane
#: spellings that refuse (gap table, reference equality) are never
#: members.
SYNC_CELL_PRIMOPS = frozenset((
    "newMutVar#", "newMVar#", "newEmptyMVar#", "newTVar#",
    "readMutVar#", "readTVar#", "readTVarIO#", "readMVar#",
    "takeMVar#", "atomically#", "maskAsyncExceptions#",
    "unmaskAsyncExceptions#", "maskUninterruptible#", "retry#",
    "writeMutVar#", "writeTVar#", "putMVar#", "isEmptyMVar#",
    "getMaskingState#",
))

#: Refused lane spellings that must stay outside the predicate (they
#: never reach emission, so a module mentioning only them keeps
#: refusing downstream exactly as before).
SYNC_CELL_REFUSED = frozenset((
    "fork#", "catch#", "orElse#", "catchSTM#", "raiseIO#",
    "sameMVar#", "sameMutVar#",
))


def _sync_cell_primops_block() -> str:
    """The ``syncCellPrimops`` list literal from the lowering source."""
    text = LOWER_SRC.read_text(encoding="utf-8")
    start = text.index("syncCellPrimops =")
    end = text.index("]", text.index("[", start))
    return text[start:end + 1]


class StmAsyncPipelineTest(unittest.TestCase):
    """One shared probe build; pos, neg, and dump legs share it."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.binary = _build_probe(ghc, Path(cls._tmp.name))

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_probe_pos_passes(self) -> None:
        run = subprocess.run(
            [str(self.binary), "pos"], capture_output=True, text=True,
            timeout=120,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        for line in POS_LINES:
            self.assertIn(line, run.stdout)

    def test_malformed_shapes_fail_closed(self) -> None:
        run = subprocess.run(
            [str(self.binary), "neg"], capture_output=True, text=True,
            timeout=120,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        for line in NEG_LINES:
            self.assertIn(line, run.stdout)


class SyncCellConditionalEmissionTest(unittest.TestCase):
    """P0 canonical linked-length follow-up triad (INV-QUAL-007).

    The unconditional ``$SyncCell`` cost every pure module 7 dead
    bytes (canonical linked length 230 vs golden 223). The fix emits
    the subtype exactly when the module uses the synchronisation
    lane. These legs pin the predicate and its gate: the regression
    leg stays with the canonical golden (tier-8 canonical gate,
    red-to-green, never weakened); the positive legs prove a
    lane-using module keeps the cell and a pure module omits it
    through the real pipeline; the negative leg proves the predicate
    is exactly the compiling lane spellings.
    """

    def test_synccell_predicate_present_after_fix(self) -> None:
        """The gate exists with its documented shape."""
        now = LOWER_SRC.read_text(encoding="utf-8")
        for needle in (
            "syncCellPrimops =",
            "usesSyncCells :: MstgModule -> Bool",
            "usesSyncCells mod_",
            "teSyncCellIdx te < recLen te",
        ):
            with self.subTest(needle=needle):
                self.assertIn(needle, now)
        self.assertIn(
            "usesSyncCells' over 'syncCellPrimops'",
            now,
            msg="conditional emission must be documented at the gate",
        )

    def test_synccell_predicate_is_exact(self) -> None:
        """The predicate is exactly the compiling lane spellings."""
        block = _sync_cell_primops_block()
        found = frozenset(re.findall(r'"([A-Za-z]+#)"', block))
        self.assertEqual(
            found, SYNC_CELL_PRIMOPS,
            msg=f"predicate drift: extra={sorted(found - SYNC_CELL_PRIMOPS)} "
            f"missing={sorted(SYNC_CELL_PRIMOPS - found)}",
        )
        for refused in SYNC_CELL_REFUSED:
            with self.subTest(refused=refused):
                self.assertNotIn(
                    f'"{refused}"', block,
                    msg=f"refused spelling in emission predicate: {refused}")

    def test_synccell_conditional_probe(self) -> None:
        """Lane module keeps the cell, pure module omits it (real
        pipeline, verified bytes both ways)."""
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "synccell"], capture_output=True,
                text=True, timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in SYNCCELL_LINES:
                self.assertIn(line, run.stdout)


class PositiveBehaviorTest(unittest.TestCase):
    def test_touched_modules_wall_werror_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            objdir = tmpdir / "obj"
            objdir.mkdir()
            proc = _typecheck(ghc, [LOWER_SRC, AST_SRC], objdir)
            self.assertEqual(
                proc.returncode, 0,
                "touched modules not -Wall -Werror clean:\n"
                + proc.stdout + proc.stderr,
            )

    def test_note_cross_references_resolve(self) -> None:
        lower = LOWER_SRC.read_text(encoding="utf-8")
        for marker in MARKERS:
            defs = sum(
                1 for line in lower.splitlines()
                if line == f"-- Note [{marker}]")
            self.assertEqual(
                defs, 1,
                msg=f"Note [{marker}] must be defined exactly once")
            self.assertGreater(
                len(re.findall(
                    r"See Note \[%s\]" % re.escape(marker), lower)),
                0,
                msg=f"{LOWER_SRC.name} must reference the new Note")

    def test_float_runs_innermost_in_chain(self) -> None:
        lower = LOWER_SRC.read_text(encoding="utf-8")
        self.assertIn(
            "optKnownCon (optKnownLit (optCopyProp (optDeadLet "
            "(optFloatClosures (optBaseHelpers (normalizeModuleForWasmGc mod_))))))",
            lower,
            msg="capturing closures must float innermost so every "
                "downstream pass observes closed top-level actions")

    def test_no_benchmark_special_casing(self) -> None:
        chunk = _new_code_chunk()
        for name in FORBIDDEN_NAMES:
            self.assertIsNone(
                re.search(r"(?<![\w$-])" + re.escape(name)
                          + r"(?![\w$-])", chunk),
                msg="new lowering mentions benchmark %r" % name)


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
                len(dumped), 6,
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

