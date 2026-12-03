#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-tier4-b3 triad (INV-QUAL-007): copy propagation.

Defect (one wasted local plus one copy per alias site on real modules):
``MstgToWasmGc`` compiled every ``MLet`` faithfully even when the bound
right-hand side was a trivial copy -- a ``MThunk`` or ``MSingleEntry``
around a bare variable or literal denotes no work, yet the stock
lowering materialized one plain local and copied the value into it, so
Tier-4 / NoFib ``.hs`` modules paid a local plus a copy for every
worker/wrapper alias and strictness renaming. ``optCopyProp`` (a total
MSTG-to-MSTG rewrite hooked into ``compileWith`` between dead-let
elimination and the known-constructor fold, covered by ``Note [Copy
propagation in WasmGC]``) rewrites every use of such a binder to the
variable or literal itself and drops the binding once unused; chains
collapse inside out. Every mismatch bails to the input shape and the
stock lowering still compiles it, so the pass only removes locals and
copies, never capability. Capture discipline is conservative: void
binders, occurrences under ``MClosure`` (stale capture lists), and
scopes binding the replacement variable never propagate, and
``MLetNoEscape`` join points are entered with an empty environment so
the nullary-join-splicing refusal downstream keeps observing the
shapes it owns.

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces ``optCopyProp``, resolved dynamically via
  ``git log --reverse --format=%P -S optCopyProp``; ``HEAD`` while
  uncommitted) has no ``optCopyProp`` marker and no new ``Note``; the
  fixed tree propagates the copies. The runtime reproducer is the
  copy-once census: pre-fix the alias let compiles to one extra
  ``local.set`` (``copy-once-set=2``: one for the copy, one for the
  construction) while post-fix only the construction remains
  (``copy-once-set=1``); the pair-twice and chain shapes drop from
  two/three sets to one the same way. Pre-fix censuses follow by code
  inspection of the stock lowering (``cmpLet`` over an ``LCStrict``
  ``MThunk`` copy emits ``local.set`` for the copy), since no
  propagation pass exists pre-fix.
* positive (+): a probe through the REAL pipeline
  (``compileModule`` + ``verifyWasmGcBytes`` + ``layoutClosureModule``
  + ``emitAndVerify``) compiles the copy-once, pair-twice, chain
  and copy-literal shapes, keeps them deterministic, and pins the
  allocation/local census (copies ``(1, 1)``, literal ``(0, 0)``: the
  tier-4-b4 known-literal fold subsumes the copy-propagated literal
  scrutinee, so no case binder survives end to end); MSTG-level checks
  pin the drop/keep boundary
  (copies drop with the propagated argument/scrutinee in place;
  shadowed, closure-captured and void copies stay); both touched-module
  typechecks are ``-Wall -Werror`` clean; the new ``Note``
  cross-reference resolves; the pass ordering (dead-let, then
  copy-prop, then known-con, preserving the tier-4-b2 chain) is pinned
  in source; and the new code names no benchmark kernel
  (INV-QUAL-006).
* negative (-): recursive, multi-binding, and unknown-constructor
  shapes (which the pass must leave alone) all fail closed with
  ``refuse-wasmgc:`` (never a crash, never a success).

INV-TEST-004: the fixtures are minimal compiler-behavior probes
mirroring ``StgToMstg`` output shapes (a strict alias let feeding a
construction, a literal feeding a primitive case), not benchmark
kernels; no benchmark, workload, or library symbol is matched.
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

MARKER = "optCopyProp"
NOTE_TITLE = "Copy propagation in WasmGC"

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

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import MstgAst
import MstgToWasmGc (compileModule, optCopyProp)
import WasmGcAst (Instr (..), WasmFunc (..), WasmModule (..))
import WasmGcClosureLayout (emitAndVerify, layoutClosureModule)

liftedR :: MstgRep
liftedR = MstgRep "lifted"

intR :: MstgRep
intR = MstgRep "int"

gCon :: String -> MstgIdent
gCon name = MstgIdent (Just "test") (Just "T") "d" name Nothing Nothing

gTy :: String -> MstgIdent
gTy name = MstgIdent (Just "test") (Just "T") "t" name Nothing Nothing

justC :: MstgIdent
justC = gCon "Just"

pairC :: MstgIdent
pairC = gCon "Pair"

unknownC :: MstgIdent
unknownC = gCon "Unknown"

maybeT :: MstgIdent
maybeT = gTy "Maybe"

pairT :: MstgIdent
pairT = gTy "Pair"

mainIdent :: MstgIdent
mainIdent = MstgIdent (Just "test") (Just "T") "v" "main" Nothing Nothing

b :: String -> Integer -> [MstgRep] -> MstgBinder
b name ord reps = MstgBinder (localIdent name ord) reps Nothing

dataCons :: [MstgDataCon]
dataCons =
  [ MstgDataCon justC maybeT 1 1 (FieldReps [liftedR])
  , MstgDataCon pairC pairT 0 2 (FieldReps [liftedR, liftedR])
  ]

tyCons :: [MstgTyCon]
tyCons =
  [ MstgTyCon maybeT [(gCon "Nothing", 0), (justC, 1)]
  , MstgTyCon pairT [(pairC, 0)]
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

qVar :: MstgArg
qVar = MVarArg (localIdent "q" 41)

pExpr :: MstgExpr
pExpr = MVar (localIdent "p" 40)

copyOnceBody :: MstgExpr
copyOnceBody =
  MLet False [MstgBind (b "b" 60 [liftedR]) (MThunk pExpr)]
    (MLet False [MstgBind (b "j" 61 [liftedR])
      (MConRhs "caf" justC [MVarArg (localIdent "b" 60)] Nothing)]
      (MVar (localIdent "j" 61)))

pairTwiceBody :: MstgExpr
pairTwiceBody =
  MLet False [MstgBind (b "b" 62 [liftedR]) (MThunk pExpr)]
    (MLet False [MstgBind (b "c" 63 [liftedR])
      (MConRhs "caf" pairC
        [MVarArg (localIdent "b" 62), MVarArg (localIdent "b" 62)] Nothing)]
      (MVar (localIdent "c" 63)))

chainBody :: MstgExpr
chainBody =
  MLet False [MstgBind (b "a" 81 [liftedR]) (MThunk pExpr)]
    (MLet False [MstgBind (b "c" 82 [liftedR])
      (MThunk (MVar (localIdent "a" 81)))]
      (MLet False [MstgBind (b "j" 83 [liftedR])
        (MConRhs "caf" justC [MVarArg (localIdent "c" 82)] Nothing)]
        (MVar (localIdent "j" 83))))

copyLitBody :: MstgExpr
copyLitBody =
  MLet False [MstgBind (b "n" 64 [intR])
    (MSingleEntry (MLit (NumberLit "int" "5")))]
    (MCase (MVar (localIdent "n" 64)) (b "wild" 65 [intR])
      (MPrimAlt intR)
      [ MstgAlt (MLitAlt (NumberLit "int" "5")) [] pExpr
      , MstgAlt MDefaultAlt [] pExpr
      ])

shadowBailBody :: MstgExpr
shadowBailBody =
  MLet False [MstgBind (b "b" 66 [liftedR]) (MThunk pExpr)]
    (MLet False [MstgBind (b "p" 40 [liftedR])
      (MConRhs "caf" justC [qVar] Nothing)]
      (MCon pairC [MVarArg (localIdent "b" 66), MVarArg (localIdent "p" 40)]))

closureBailBody :: MstgExpr
closureBailBody =
  MLet False [MstgBind (b "b" 67 [liftedR]) (MThunk pExpr)]
    (MLet False [MstgBind (b "k" 68 [liftedR])
      (MClosure "reentrant" "current" []
        [b "q" 42 [liftedR]] (MVar (localIdent "b" 67))
        (Just [liftedR]) Nothing)]
      (MVar (localIdent "k" 68)))

voidKeptBody :: MstgExpr
voidKeptBody =
  MLet False
    [MstgBind (MstgBinder (localIdent "v" 80) [] Nothing) (MThunk pExpr)]
    pExpr

entryBodyOf :: MstgModule -> MstgExpr
entryBodyOf m = case mstgItems m of
  [MBindGroup False [MstgBind _ (MClosure _ _ _ _ body _ _)]] -> body
  _ -> error "probe: unexpected top-level shape"

isCopyBody :: MstgExpr -> Bool
isCopyBody sub = case sub of
  MVar _ -> True
  MLit _ -> True
  _ -> False

isCopyRhs :: MstgRhs -> Bool
isCopyRhs rhs = case rhs of
  MThunk sub -> isCopyBody sub
  MSingleEntry sub -> isCopyBody sub
  _ -> False

hasCopyLetRhs :: MstgRhs -> Bool
hasCopyLetRhs rhs = case rhs of
  MClosure _ _ _ _ body _ _ -> hasCopyLetExpr body
  MThunk sub -> hasCopyLetExpr sub
  MSingleEntry sub -> hasCopyLetExpr sub
  MConRhs _ _ _ _ -> False
  MSelector _ _ _ -> False

hasCopyLetAlt :: MstgAlt -> Bool
hasCopyLetAlt (MstgAlt _ _ body) = hasCopyLetExpr body

hasCopyLetExpr :: MstgExpr -> Bool
hasCopyLetExpr expr = case expr of
  MApp _ _ -> False
  MVar _ -> False
  MLit _ -> False
  MCon _ _ -> False
  MOp _ _ _ _ -> False
  MCase scrut _ _ alts -> hasCopyLetExpr scrut || any hasCopyLetAlt alts
  MLet _ binds body ->
    any (\\(MstgBind _ rhs) -> isCopyRhs rhs || hasCopyLetRhs rhs) binds
      || hasCopyLetExpr body
  MLetNoEscape _ binds body ->
    any (\\(MstgBind _ rhs) -> isCopyRhs rhs || hasCopyLetRhs rhs) binds
      || hasCopyLetExpr body
  MTick _ sub -> hasCopyLetExpr sub
  MDirectCall _ _ _ -> False
  MPureRecCall _ _ _ _ -> False
  MUnboxedReturn _ _ -> False
  MAllocCon _ _ _ -> False
  MAllocSelector _ _ _ -> False
  MSpeculativeEval _ fast slow ->
    hasCopyLetExpr fast || hasCopyLetExpr slow
  MRegionVirtualCon _ _ -> False
  MTmcLoop _ _ body _ _ _ -> hasCopyLetExpr body
  MManagedSlice _ _ _ -> False
  MSimdCountedLoop _ _ _ body -> hasCopyLetExpr body
  MMakeHaskellWeak _ _ _ -> False
  MChargeBytes _ sub -> hasCopyLetExpr sub

conRhsArgsOf :: MstgExpr -> Maybe [MstgArg]
conRhsArgsOf expr = case expr of
  MLet False [MstgBind _ (MConRhs _ _ args _)] _ -> Just args
  _ -> Nothing

caseScrutOf :: MstgExpr -> Maybe MstgExpr
caseScrutOf expr = case expr of
  MCase scrut _ _ _ -> Just scrut
  _ -> Nothing

countInstr :: (Instr -> Bool) -> [Instr] -> Int
countInstr p = sum . map go
  where
    go i = (if p i then 1 else 0) + case i of
      I_Block _ xs -> countInstr p xs
      I_Loop _ xs -> countInstr p xs
      I_If _ xs ys -> countInstr p xs + countInstr p ys
      _ -> 0

isNew :: Instr -> Bool
isNew i = case i of
  I_StructNew _ -> True
  _ -> False

isSet :: Instr -> Bool
isSet i = case i of
  I_LocalSet _ -> True
  _ -> False

census :: WasmModule -> (Int, Int)
census wmod =
  let codes = concatMap wfBody (wmFuncs wmod)
  in (countInstr isNew codes, countInstr isSet codes)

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
        hPutStrLn stderr (label ++ ": WRONG REFUSAL: " ++ err)
        exitFailure
  Right _ -> do
    hPutStrLn stderr (label ++ ": UNEXPECTEDLY ACCEPTED")
    exitFailure

runShape :: String -> [MstgBinder] -> MstgExpr -> Int -> Int -> IO ()
runShape name params body wantNew wantSet = do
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
      let (nNew, nSet) = census wmod
      check (name ++ "-new=" ++ show nNew) (nNew == wantNew)
      check (name ++ "-set=" ++ show nSet) (nSet == wantSet)
      case layoutClosureModule wasmGcProfile mod_ mainIdent of
        Left err -> do
          hPutStrLn stderr (name ++ " layout: " ++ err)
          exitFailure
        Right _ -> check (name ++ "-layout") True

runMstgDrop :: String -> [MstgBinder] -> MstgExpr -> IO ()
runMstgDrop name params body =
  check (name ++ "-dropped")
    (not (hasCopyLetExpr (entryBodyOf (optCopyProp (mkModule name params body)))))

runMstgKeep :: String -> [MstgBinder] -> MstgExpr -> IO ()
runMstgKeep name params body =
  check (name ++ "-kept")
    (hasCopyLetExpr (entryBodyOf (optCopyProp (mkModule name params body))))

runPos :: IO ()
runPos = do
  runShape "copy-once" oneParam copyOnceBody 1 1
  runShape "pair-twice" oneParam pairTwiceBody 1 1
  runShape "chain" oneParam chainBody 1 1
  runShape "copy-lit" oneParam copyLitBody 0 0
  runMstgDrop "mstg-copy-once" oneParam copyOnceBody
  runMstgDrop "mstg-pair-twice" oneParam pairTwiceBody
  runMstgDrop "mstg-chain" oneParam chainBody
  runMstgDrop "mstg-copy-lit" oneParam copyLitBody
  runMstgKeep "mstg-shadow" twoParams shadowBailBody
  runMstgKeep "mstg-closure" oneParam closureBailBody
  runMstgKeep "mstg-void" oneParam voidKeptBody
  check "mstg-pair-args"
    (conRhsArgsOf (entryBodyOf
      (optCopyProp (mkModule "p" oneParam pairTwiceBody)))
      == Just [pVar, pVar])
  check "mstg-once-arg"
    (conRhsArgsOf (entryBodyOf
      (optCopyProp (mkModule "o" oneParam copyOnceBody)))
      == Just [pVar])
  check "mstg-lit-scrut"
    (caseScrutOf (entryBodyOf
      (optCopyProp (mkModule "l" oneParam copyLitBody)))
      == Just (MLit (NumberLit "int" "5")))
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-rec-let" "single-binding"
    (compileModule wasmGcProfile (mkModule "NegRec" oneParam
      (MLet True [MstgBind (b "j" 70 [liftedR])
        (MConRhs "caf" justC [pVar] Nothing)]
        (MVar (localIdent "j" 70)))) mainIdent)
  checkLeft "neg-multi-let" "single-binding"
    (compileModule wasmGcProfile (mkModule "NegMulti" oneParam
      (MLet False
        [ MstgBind (b "j" 71 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)
        , MstgBind (b "k" 72 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)
        ]
        (MVar (localIdent "j" 71)))) mainIdent)
  checkLeft "neg-unknown-live" "unknown constructor"
    (compileModule wasmGcProfile (mkModule "NegUnknown" oneParam
      (MLet False [MstgBind (b "j" 73 [liftedR])
        (MConRhs "caf" unknownC [pVar] Nothing)]
        (MVar (localIdent "j" 73)))) mainIdent)
  putStrLn "NEG-OK"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["pos"] -> runPos
    ["neg"] -> runNeg
    _ -> do
      hPutStrLn stderr "probe needs one mode argument (pos | neg)"
      exitFailure
"""


def _build_probe(ghc: str, tmpdir: Path) -> Path:
    src = tmpdir / "Tier4B3Probe.hs"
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
        self.assertIn("single-binding", now)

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
    def test_copy_shapes_verify(self) -> None:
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
                "copy-once-compiles: OK",
                "copy-once-verifies: OK",
                "copy-once-deterministic: OK",
                "copy-once-new=1: OK",
                "copy-once-set=1: OK",
                "copy-once-layout: OK",
                "pair-twice-compiles: OK",
                "pair-twice-verifies: OK",
                "pair-twice-deterministic: OK",
                "pair-twice-new=1: OK",
                "pair-twice-set=1: OK",
                "pair-twice-layout: OK",
                "chain-compiles: OK",
                "chain-verifies: OK",
                "chain-deterministic: OK",
                "chain-new=1: OK",
                "chain-set=1: OK",
                "chain-layout: OK",
                "copy-lit-compiles: OK",
                "copy-lit-verifies: OK",
                "copy-lit-deterministic: OK",
                "copy-lit-new=0: OK",
                "copy-lit-set=0: OK",
                "copy-lit-layout: OK",
                "mstg-copy-once-dropped: OK",
                "mstg-pair-twice-dropped: OK",
                "mstg-chain-dropped: OK",
                "mstg-copy-lit-dropped: OK",
                "mstg-shadow-kept: OK",
                "mstg-closure-kept: OK",
                "mstg-void-kept: OK",
                "mstg-pair-args: OK",
                "mstg-once-arg: OK",
                "mstg-lit-scrut: OK",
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

    def test_copyprop_runs_between_deadlet_and_knowncon(self) -> None:
        lower = LOWER_SRC.read_text(encoding="utf-8")
        self.assertIn(
            "optKnownCon (optCopyProp (optDeadLet (normalizeModuleForWasmGc mod_)))",
            lower,
            msg="copy propagation must run after dead-let elimination "
                "and before constructor folding so folded sites keep "
                "their existing censuses")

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
                "NEG-OK",
            ):
                self.assertIn(line, run.stdout)


if __name__ == "__main__":
    unittest.main()

