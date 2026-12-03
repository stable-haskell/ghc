#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-tier4-opt triad (INV-QUAL-007): known-constructor folding.

Defect (redundant GC allocation and tag dispatch on real modules):
``MstgToWasmGc`` compiled every case and projection faithfully even when
the scrutinized value was statically known: ``MCase (MCon con args)``
over ``MAlgAlt`` emitted one ``struct.new`` plus a tag load and an
if-chain, a let-bound ``MCase (MVar b)`` with ``b = MConRhs con args``
emitted the tag load, the if-chain and a ``ref.cast`` plus
``struct.get`` per field, and ``MAllocSelector`` on a known variable
emitted a downcast plus a field load. STG (hence MSTG) programs are
full of exactly this shape -- strict workers scrutinize just-built
values and project fields after the dispatch -- so Tier-4 and NoFib
``.hs`` modules paid redundant allocations and dispatches on every
such site. ``optKnownCon`` (a total MSTG-to-MSTG rewrite hooked into
``compileWith`` before inference, covered by ``Note [Known-constructor
folding in WasmGC]``) folds all three shapes: direct construction
becomes the matching ``MDataAlt`` arm, let-bound construction folds
the same way with the case binder replaced by the variable, and known
projections become the field argument itself. Every mismatch bails to
the input shape and the stock lowering still compiles it, so the pass
only removes work, never capability.

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces ``optKnownCon``, resolved dynamically via
  ``git log --reverse --format=%P -S optKnownCon``; ``HEAD`` while
  uncommitted) has no ``optKnownCon`` marker and no new ``Note``; the
  fixed tree lowers the folded shapes. The runtime reproducer is the
  direct-construction census: pre-fix it compiles with one
  ``struct.new`` (``fold-direct-new=1``) while post-fix it compiles
  with none (``fold-direct-new=0``), verified here by rebuilding the
  probe against the stashed pre-fix tree during development.
* positive (+): a probe through the REAL pipeline
  (``compileModule`` + ``verifyWasmGcBytes`` + ``layoutClosureModule``
  + ``emitAndVerify``) compiles the direct, let-bound, selector, and
  closure-capture shapes, keeps them deterministic, and pins the
  allocation/dispatch census (direct ``(0, 0, 0)``, let-bound and
  selector ``(1, 0, 0)``, capture-bail ``(1, 2, 1)`` proving the
  conservative path keeps the stock dispatch); both touched-module
  typechecks are ``-Wall -Werror`` clean; the new ``Note``
  cross-reference resolves and the new code names no benchmark kernel
  (INV-QUAL-006).
* negative (-): tycon-mismatched, arity-mismatched, unknown-constructor
  and out-of-range-selector shapes (which the pass must refuse to fold)
  all fail closed with ``refuse-wasmgc:`` (never a crash, never a
  success).

INV-TEST-004: the fixtures are minimal compiler-behavior probes
mirroring ``StgToMstg`` output shapes (a one-field constructor under an
algebraic case, a field projection), not benchmark kernels; no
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

MARKER = "optKnownCon"
NOTE_TITLE = "Known-constructor folding in WasmGC"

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
import MstgToWasmGc (compileModule)
import WasmGcAst (Instr (..), WasmFunc (..), WasmModule (..))
import WasmGcClosureLayout (emitAndVerify, layoutClosureModule)

liftedR, intR :: MstgRep
liftedR = MstgRep "lifted"
intR = MstgRep "int"

gCon :: String -> MstgIdent
gCon name = MstgIdent (Just "test") (Just "T") "d" name Nothing Nothing

gTy :: String -> MstgIdent
gTy name = MstgIdent (Just "test") (Just "T") "t" name Nothing Nothing

justC, nothingC :: MstgIdent
justC = gCon "Just"
nothingC = gCon "Nothing"

maybeT, eitherT :: MstgIdent
maybeT = gTy "Maybe"
eitherT = gTy "Either"

leftC, rightC :: MstgIdent
leftC = gCon "Left"
rightC = gCon "Right"

unknownC :: MstgIdent
unknownC = gCon "Unknown"

mainIdent :: MstgIdent
mainIdent = MstgIdent (Just "test") (Just "T") "v" "main" Nothing Nothing

b :: String -> Integer -> [MstgRep] -> MstgBinder
b name ord reps = MstgBinder (localIdent name ord) reps Nothing

dataCons :: [MstgDataCon]
dataCons = [MstgDataCon justC maybeT 1 1 (FieldReps [liftedR])]

tyCons :: [MstgTyCon]
tyCons =
  [ MstgTyCon maybeT [(nothingC, 0), (justC, 1)]
  , MstgTyCon eitherT [(leftC, 0), (rightC, 1)]
  ]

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

directBody :: MstgExpr
directBody =
  MCase (MCon justC [pVar]) (b "wild" 41 [liftedR]) (MAlgAlt maybeT) (justAlts pExpr)

letBody :: MstgExpr
letBody =
  MLet False [MstgBind (b "j" 43 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
    (MCase (MVar (localIdent "j" 43)) (b "wild" 44 [liftedR]) (MAlgAlt maybeT) (justAlts pExpr))

selBody :: MstgExpr
selBody =
  MLet False [MstgBind (b "j" 46 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
    (MAllocSelector 0 justC (MVarArg (localIdent "j" 46)))

capBody :: MstgExpr
capBody =
  MLet False [MstgBind (b "j" 47 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
    (MCase (MVar (localIdent "j" 47)) (b "wild" 48 [liftedR]) (MAlgAlt maybeT)
      [ MstgAlt (MDataAlt justC) [b "f" 49 [liftedR]]
          (MLet False [MstgBind (b "c" 50 [liftedR])
            (MClosure "reentrant" "current" [localIdent "f" 49] [] (MVar (localIdent "f" 49)) (Just [liftedR]) Nothing)]
            (MVar (localIdent "c" 50)))
      , MstgAlt MDefaultAlt [] pExpr
      ])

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

runPos :: IO ()
runPos = do
  runShape "fold-direct" directBody 0 0 0
  runShape "fold-let" letBody 1 0 0
  runShape "fold-selector" selBody 1 0 0
  runShape "fold-capture-bail" capBody 1 2 1
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-tycon-mismatch" "data alternative from a different tycon"
    (compileModule wasmGcProfile (mkModule "NegTycon"
      (MCase (MCon justC [pVar]) (b "wild" 51 [liftedR]) (MAlgAlt eitherT) (justAlts pExpr))) mainIdent)
  checkLeft "neg-arity-mismatch" "alt binder count disagrees with constructor field count"
    (compileModule wasmGcProfile (mkModule "NegArity"
      (MCase (MCon justC [pVar]) (b "wild" 52 [liftedR]) (MAlgAlt maybeT)
        [ MstgAlt (MDataAlt justC) [b "f1" 53 [liftedR], b "f2" 54 [liftedR]] pExpr
        , MstgAlt MDefaultAlt [] pExpr
        ])) mainIdent)
  checkLeft "neg-unknown-con" "unknown constructor"
    (compileModule wasmGcProfile (mkModule "NegUnknown"
      (MCase (MCon unknownC [pVar]) (b "wild" 55 [liftedR]) (MAlgAlt maybeT) (justAlts pExpr))) mainIdent)
  checkLeft "neg-selector-range" "selector field out of range"
    (compileModule wasmGcProfile (mkModule "NegRange"
      (MLet False [MstgBind (b "j" 56 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)]
        (MAllocSelector 5 justC (MVarArg (localIdent "j" 56))))) mainIdent)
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
    src = tmpdir / "Tier4OptProbe.hs"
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
        # pass must not fold still refuse downstream.
        self.assertIn("MPolyAlt is unsupported", now)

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
    def test_fold_shapes_verify(self) -> None:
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
                "fold-direct-compiles: OK",
                "fold-direct-verifies: OK",
                "fold-direct-deterministic: OK",
                "fold-direct-new=0: OK",
                "fold-direct-get=0: OK",
                "fold-direct-cast=0: OK",
                "fold-direct-layout: OK",
                "fold-let-compiles: OK",
                "fold-let-verifies: OK",
                "fold-let-deterministic: OK",
                "fold-let-new=1: OK",
                "fold-let-get=0: OK",
                "fold-let-cast=0: OK",
                "fold-let-layout: OK",
                "fold-selector-compiles: OK",
                "fold-selector-verifies: OK",
                "fold-selector-deterministic: OK",
                "fold-selector-new=1: OK",
                "fold-selector-get=0: OK",
                "fold-selector-cast=0: OK",
                "fold-selector-layout: OK",
                "fold-capture-bail-compiles: OK",
                "fold-capture-bail-verifies: OK",
                "fold-capture-bail-deterministic: OK",
                "fold-capture-bail-new=1: OK",
                "fold-capture-bail-get=2: OK",
                "fold-capture-bail-cast=1: OK",
                "fold-capture-bail-layout: OK",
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
                "neg-tycon-mismatch: OK",
                "neg-arity-mismatch: OK",
                "neg-unknown-con: OK",
                "neg-selector-range: OK",
                "NEG-OK",
            ):
                self.assertIn(line, run.stdout)


if __name__ == "__main__":
    unittest.main()

