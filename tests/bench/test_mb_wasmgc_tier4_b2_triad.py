#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-tier4-b2 triad (INV-QUAL-007): dead-let elimination.

Defect (redundant allocation and instruction bytes on real modules):
``MstgToWasmGc`` compiled every ``MLet`` faithfully even when the bound
variable was never used: a dead ``MConRhs`` still emitted one
``struct.new``, a dead ``MSelector`` still emitted a ``ref.cast`` plus
a ``struct.get``, and a dead pure thunk still bound its value. STG
(hence MSTG) programs carry dead bindings from inlining,
specialization, and worker/wrapper splits, and Tier-4 / NoFib ``.hs``
modules pay the dead allocation on every such site. ``optDeadLet`` (a
total MSTG-to-MSTG rewrite hooked into ``compileWith`` before
constructor folding, covered by ``Note [Dead-let elimination in
WasmGC]``) drops single nonrecursive lets whose binder is unused and
whose right-hand side is pure (constructor and closure allocation,
field projection, pure thunk bodies); every impure, recursive,
multi-binding, or no-escape shape keeps the binding and the stock
lowering still compiles it, so the pass only removes dead work, never
capability. Running before constructor folding keeps every folded
shape on its existing allocation census.

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces ``optDeadLet``, resolved dynamically via
  ``git log --reverse --format=%P -S optDeadLet``; ``HEAD`` while
  uncommitted) has no ``optDeadLet`` marker and no new ``Note``; the
  fixed tree lowers the folded shapes. The runtime reproducer is the
  dead-construction census: pre-fix the dead ``MConRhs`` let compiles
  to one ``struct.new`` (``dead-con-new=1``) while post-fix the let is
  gone (``dead-con-new=0``); the nested dead shape drops from
  ``(1, 1, 1)`` to ``(0, 0, 0)``. Pre-fix censuses follow by code
  inspection of the stock lowering (``cmpLet`` over ``LCPlain``
  ``MConRhs`` emits ``struct.new``; ``MSelector`` emits the downcast
  plus the field load), since no elimination pass exists pre-fix.
* positive (+): a probe through the REAL pipeline
  (``compileModule`` + ``verifyWasmGcBytes`` + ``layoutClosureModule``
  + ``emitAndVerify``) compiles the dead-con, dead-nested,
  dead-thunk, and live-con shapes, keeps them deterministic, and pins
  the allocation/dispatch census (dead shapes ``(0, 0, 0)``, live
  control ``(1, 0, 0)`` proving used bindings survive); MSTG-level
  checks pin the drop/keep boundary directly (pure dead lets drop,
  call/case/recursive/no-escape lets stay); both touched-module
  typechecks are ``-Wall -Werror`` clean; the new ``Note``
  cross-reference resolves; the pass ordering (dead-let before
  known-con) is pinned in source; and the new code names no benchmark
  kernel (INV-QUAL-006).
* negative (-): recursive, multi-binding, and unknown-constructor
  shapes (which the pass must refuse to drop or fold) all fail closed
  with ``refuse-wasmgc:`` (never a crash, never a success).

INV-TEST-004: the fixtures are minimal compiler-behavior probes
mirroring ``StgToMstg`` output shapes (a dead constructor binding, a
dead projection, a dead pure thunk), not benchmark kernels; no
benchmark, workload, or library symbol is matched.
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

MARKER = "optDeadLet"
NOTE_TITLE = "Dead-let elimination in WasmGC"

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
import MstgToWasmGc (compileModule, optDeadLet)
import WasmGcAst (Instr (..), WasmFunc (..), WasmModule (..))
import WasmGcClosureLayout (emitAndVerify, layoutClosureModule)

liftedR :: MstgRep
liftedR = MstgRep "lifted"

gCon :: String -> MstgIdent
gCon name = MstgIdent (Just "test") (Just "T") "d" name Nothing Nothing

gTy :: String -> MstgIdent
gTy name = MstgIdent (Just "test") (Just "T") "t" name Nothing Nothing

justC :: MstgIdent
justC = gCon "Just"

unknownC :: MstgIdent
unknownC = gCon "Unknown"

maybeT :: MstgIdent
maybeT = gTy "Maybe"

mainIdent :: MstgIdent
mainIdent = MstgIdent (Just "test") (Just "T") "v" "main" Nothing Nothing

b :: String -> Integer -> [MstgRep] -> MstgBinder
b name ord reps = MstgBinder (localIdent name ord) reps Nothing

dataCons :: [MstgDataCon]
dataCons = [MstgDataCon justC maybeT 1 1 (FieldReps [liftedR])]

tyCons :: [MstgTyCon]
tyCons = [MstgTyCon maybeT [(gCon "Nothing", 0), (justC, 1)]]

mkModule :: String -> MstgExpr -> MstgModule
mkModule name body =
  MstgModule "test" name "wasmgc" "3.0" [] [] dataCons tyCons []
    [MBindGroup False [entry]]
  where
    entry = MstgBind
      (MstgBinder mainIdent [liftedR] (Just False))
      (MClosure "reentrant" "current" [] [b "p" 40 [liftedR]] body (Just [liftedR]) Nothing)

pVar :: MstgArg
pVar = MVarArg (localIdent "p" 40)

pExpr :: MstgExpr
pExpr = MVar (localIdent "p" 40)

justAlts :: MstgExpr -> [MstgAlt]
justAlts def =
  [ MstgAlt (MDataAlt justC) [b "f" 42 [liftedR]] (MVar (localIdent "f" 42))
  , MstgAlt MDefaultAlt [] def
  ]

deadConBody :: MstgExpr
deadConBody =
  MLet False [MstgBind (b "j" 60 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
    pExpr

deadNestedBody :: MstgExpr
deadNestedBody =
  MLet False [MstgBind (b "j" 61 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
    (MLet False [MstgBind (b "s" 62 [liftedR])
      (MSelector 0 justC (MVarArg (localIdent "j" 61)))]
      pExpr)

deadThunkBody :: MstgExpr
deadThunkBody =
  MLet False [MstgBind (b "t" 63 [liftedR]) (MThunk (MCon justC [pVar]))]
    pExpr

liveConBody :: MstgExpr
liveConBody =
  MLet False [MstgBind (b "j" 64 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
    (MVar (localIdent "j" 64))

effectCallBody :: MstgExpr
effectCallBody =
  MLet False [MstgBind (b "t" 65 [liftedR]) (MThunk (MApp mainIdent [pVar]))]
    pExpr

caseKeptBody :: MstgExpr
caseKeptBody =
  MLet False [MstgBind (b "t" 66 [liftedR])
    (MThunk (MCase pExpr (b "wild" 67 [liftedR]) (MAlgAlt maybeT) (justAlts pExpr)))]
    pExpr

recKeptBody :: MstgExpr
recKeptBody =
  MLet True [MstgBind (b "j" 68 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
    pExpr

noescapeKeptBody :: MstgExpr
noescapeKeptBody =
  MLetNoEscape False
    [MstgBind (b "j" 69 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
    pExpr

entryBodyOf :: MstgModule -> MstgExpr
entryBodyOf m = case mstgItems m of
  [MBindGroup False [MstgBind _ (MClosure _ _ _ _ body _ _)]] -> body
  _ -> error "probe: unexpected top-level shape"

hasLetAlt :: MstgAlt -> Bool
hasLetAlt (MstgAlt _ _ body) = hasLetExpr body

hasLetExpr :: MstgExpr -> Bool
hasLetExpr expr = case expr of
  MApp _ _ -> False
  MVar _ -> False
  MLit _ -> False
  MCon _ _ -> False
  MOp _ _ _ _ -> False
  MCase scrut _ _ alts -> hasLetExpr scrut || any hasLetAlt alts
  MLet _ _ _ -> True
  MLetNoEscape _ _ _ -> True
  MTick _ sub -> hasLetExpr sub
  MDirectCall _ _ _ -> False
  MPureRecCall _ _ _ _ -> False
  MUnboxedReturn _ _ -> False
  MAllocCon _ _ _ -> False
  MAllocSelector _ _ _ -> False
  MSpeculativeEval _ fast slow -> hasLetExpr fast || hasLetExpr slow
  MRegionVirtualCon _ _ -> False
  MTmcLoop _ _ body _ _ _ -> hasLetExpr body
  MManagedSlice _ _ _ -> False
  MSimdCountedLoop _ _ _ body -> hasLetExpr body
  MMakeHaskellWeak _ _ _ -> False
  MChargeBytes _ sub -> hasLetExpr sub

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

isGet :: Instr -> Bool
isGet i = case i of
  I_StructGet _ _ -> True
  _ -> False

isCast :: Instr -> Bool
isCast i = case i of
  I_RefCast _ -> True
  _ -> False

census :: WasmModule -> (Int, Int, Int)
census wmod =
  let codes = concatMap wfBody (wmFuncs wmod)
  in (countInstr isNew codes, countInstr isGet codes, countInstr isCast codes)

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

runShape :: String -> MstgExpr -> Int -> Int -> Int -> IO ()
runShape name body wantNew wantGet wantCast = do
  let mod_ = mkModule name body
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
      let (nNew, nGet, nCast) = census wmod
      check (name ++ "-new=" ++ show nNew) (nNew == wantNew)
      check (name ++ "-get=" ++ show nGet) (nGet == wantGet)
      check (name ++ "-cast=" ++ show nCast) (nCast == wantCast)
      case layoutClosureModule wasmGcProfile mod_ mainIdent of
        Left err -> do
          hPutStrLn stderr (name ++ " layout: " ++ err)
          exitFailure
        Right _ -> check (name ++ "-layout") True

runMstgDrop :: String -> MstgExpr -> IO ()
runMstgDrop name body =
  check (name ++ "-dropped")
    (not (hasLetExpr (entryBodyOf (optDeadLet (mkModule name body)))))

runMstgKeep :: String -> MstgExpr -> IO ()
runMstgKeep name body =
  check (name ++ "-kept")
    (hasLetExpr (entryBodyOf (optDeadLet (mkModule name body)))))

runPos :: IO ()
runPos = do
  runShape "dead-con" deadConBody 0 0 0
  runShape "dead-nested" deadNestedBody 0 0 0
  runShape "dead-thunk" deadThunkBody 0 0 0
  runShape "live-con" liveConBody 1 0 0
  runMstgDrop "mstg-dead-con" deadConBody
  runMstgDrop "mstg-dead-thunk" deadThunkBody
  runMstgKeep "mstg-effect-call" effectCallBody
  runMstgKeep "mstg-case" caseKeptBody
  runMstgKeep "mstg-rec" recKeptBody
  runMstgKeep "mstg-noescape" noescapeKeptBody
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-rec-let" "single-binding"
    (compileModule wasmGcProfile (mkModule "NegRec"
      (MLet True [MstgBind (b "j" 70 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
        (MVar (localIdent "j" 70)))) mainIdent)
  checkLeft "neg-multi-let" "single-binding"
    (compileModule wasmGcProfile (mkModule "NegMulti"
      (MLet False
        [ MstgBind (b "j" 71 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)
        , MstgBind (b "k" 72 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)
        ]
        (MVar (localIdent "j" 71)))) mainIdent)
  checkLeft "neg-unknown-live" "unknown constructor"
    (compileModule wasmGcProfile (mkModule "NegUnknown"
      (MLet False [MstgBind (b "j" 73 [liftedR]) (MConRhs "caf" unknownC [pVar] Nothing)]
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
    src = tmpdir / "Tier4B2Probe.hs"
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
        # pass must not drop still refuse downstream.
        self.assertIn("only single-binding nonrecursive lets supported", now)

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
    def test_dead_shapes_verify(self) -> None:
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
                "dead-con-compiles: OK",
                "dead-con-verifies: OK",
                "dead-con-deterministic: OK",
                "dead-con-new=0: OK",
                "dead-con-get=0: OK",
                "dead-con-cast=0: OK",
                "dead-con-layout: OK",
                "dead-nested-compiles: OK",
                "dead-nested-verifies: OK",
                "dead-nested-deterministic: OK",
                "dead-nested-new=0: OK",
                "dead-nested-get=0: OK",
                "dead-nested-cast=0: OK",
                "dead-nested-layout: OK",
                "dead-thunk-compiles: OK",
                "dead-thunk-verifies: OK",
                "dead-thunk-deterministic: OK",
                "dead-thunk-new=0: OK",
                "dead-thunk-get=0: OK",
                "dead-thunk-cast=0: OK",
                "dead-thunk-layout: OK",
                "live-con-compiles: OK",
                "live-con-verifies: OK",
                "live-con-deterministic: OK",
                "live-con-new=1: OK",
                "live-con-get=0: OK",
                "live-con-cast=0: OK",
                "live-con-layout: OK",
                "mstg-dead-con-dropped: OK",
                "mstg-dead-thunk-dropped: OK",
                "mstg-effect-call-kept: OK",
                "mstg-case-kept: OK",
                "mstg-rec-kept: OK",
                "mstg-noescape-kept: OK",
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

    def test_deadlet_runs_before_knowncon(self) -> None:
        lower = LOWER_SRC.read_text(encoding="utf-8")
        self.assertIn(
            "optKnownCon (optDeadLet (normalizeModuleForWasmGc mod_))",
            lower,
            msg="dead-let elimination must run before constructor folding "
                "so folded shapes keep their existing censuses")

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
