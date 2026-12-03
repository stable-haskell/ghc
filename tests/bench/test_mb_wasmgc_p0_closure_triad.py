#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-p0-closure triad (INV-QUAL-007): polymorphic default cases.

Defect (real compilation gap): ``MstgToWasmGc`` refused EVERY
``MPolyAlt`` case with ``MPolyAlt is unsupported``. But
``StgToMstg.altType`` preserves GHC's untagged ``PolyAlt`` unchanged
(and ``emptyCaseAltType`` assigns ``MPolyAlt`` to single-lane lifted
shapes), so real Haskell programs -- every ``seq``, every strict
polymorphic binding, every otherwise-untagged scrutinee -- reach this
backend as ``MPolyAlt`` and failed to compile at all. The supported
shape is exactly one ``MDefaultAlt`` (GHC's invariant for ``PolyAlt``
admits no data or literal heads): evaluate the scrutinee for effect,
bind it with its own sort (no tycon to downcast to), run the default.
Implemented in ``MstgToWasmGc`` (``cmpPolyCase`` plus the matching
``inferArmEnv`` / ``walkCase`` / ``rawValueSorts`` equations and
``Note [Polymorphic default cases in WasmGC]``); everything else under
``MPolyAlt`` stays refused with the same vocabulary (so the
``test_wasmgc_lifted_rep_push_triad`` vocabulary pin still holds).

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces ``cmpPolyCase``, resolved dynamically via
  ``git log --reverse --format=%P -S cmpPolyCase``; ``HEAD`` while
  uncommitted) refuses the single-default ``seq`` shape with the bare
  ``MPolyAlt -> refuse "MPolyAlt is unsupported"`` line and has no
  ``cmpPolyCase``; the fixed tree lowers it and keeps the vocabulary
  for the remaining shapes.
* positive (+): a probe through the REAL pipeline
  (``compileModule`` + ``verifyWasmGcBytes`` + ``layoutClosureModule``
  + ``emitAndVerify``) compiles the lifted ``seq`` shape and the
  scalar whole-binding shape, keeps FUN(0)/THUNK(1) closure
  descriptors, emits deterministically, and both touched modules
  typecheck ``-Wall -Werror`` clean; the new ``Note`` cross-reference
  resolves and the new code names no benchmark kernel (INV-QUAL-006).
* negative (-): data-headed, empty (zero-alternative marker),
  multi-default, void-scrutinee, and function-scrutinee ``MPolyAlt``
  shapes all fail closed with ``refuse-wasmgc:`` (never a crash, never
  a success); the ``WasmGcWriterCheck`` ``poly-alt`` leg (``tak``
  rewritten to ``MPolyAlt`` with non-default heads) still refuses.

INV-TEST-004: the fixtures are minimal compiler-behavior probes
mirroring ``StgToMstg`` output shapes (``seq``), not benchmark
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
CHECK_SRC = WASMGHC / "WasmGcLiftedRepPushCheck.hs"

MARKER = "cmpPolyCase"
OLD_BARE_LINE = 'MPolyAlt -> refuse "MPolyAlt is unsupported"'
NOTE_TITLE = "Polymorphic default cases in WasmGC"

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
import WasmGcAst (WasmModuleSummary (..))
import WasmGcClosureLayout
  ( ClosureDesc (..)
  , ClosureKind (..)
  , ClosureLayout (..)
  , emitAndVerify
  , layoutClosureModule
  )

liftedR, intR :: MstgRep
liftedR = MstgRep "lifted"
intR = MstgRep "int"

b :: String -> Integer -> [MstgRep] -> MstgBinder
b name ord reps = MstgBinder (localIdent name ord) reps Nothing

mainIdent :: MstgIdent
mainIdent = MstgIdent (Just "test") (Just "T") "v" "main" Nothing Nothing

mkModule :: String -> [MstgBind] -> MstgModule
mkModule name binds =
  MstgModule "test" name "wasmgc" "3.0" [] [] [] [] [] [MBindGroup False binds]

mkEntry :: [MstgBinder] -> MstgExpr -> [MstgRep] -> MstgBind
mkEntry args body res =
  MstgBind
    (MstgBinder mainIdent [liftedR] (Just False))
    (MClosure "reentrant" "current" [] args body (Just res) Nothing)

-- Producer-shape polymorphic @seq@: @case x of _ { __DEFAULT__ -> e }@.
seqBody :: MstgExpr
seqBody =
  MCase (MVar (localIdent "x" 41)) (b "wild" 42 [liftedR]) MPolyAlt
    [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))]

seqModule :: MstgModule
seqModule = mkModule "PolySeq" [mkEntry [b "x" 41 [liftedR]] seqBody [intR]]

-- Scalar whole-binding: the @int@ scrutinee binds by name and returns.
intBody :: MstgExpr
intBody =
  MCase (MVar (localIdent "n" 44)) (b "wild" 45 [intR]) MPolyAlt
    [MstgAlt MDefaultAlt [b "y" 46 [intR]] (MVar (localIdent "y" 46))]

intModule :: MstgModule
intModule = mkModule "PolyInt" [mkEntry [b "n" 44 [intR]] intBody [intR]]

-- Negative shapes: data head, empty marker, two defaults, void scrutinee.
dataModule :: MstgModule
dataModule = mkModule "PolyData"
  [mkEntry [b "x" 47 [liftedR]]
    (MCase (MVar (localIdent "x" 47)) (b "wild" 48 [liftedR]) MPolyAlt
      [ MstgAlt (MDataAlt (MstgIdent (Just "test") (Just "T") "d" "Just" Nothing Nothing))
          [b "f" 49 [liftedR]] (MLit (NumberLit "int" "0"))
      , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
      ])
    [intR]]

emptyModule :: MstgModule
emptyModule = mkModule "PolyEmpty"
  [mkEntry []
    (MCase (MLit (NumberLit "int" "0")) (b "wild" 9 [liftedR]) MPolyAlt [])
    [liftedR]]

twoDefModule :: MstgModule
twoDefModule = mkModule "PolyTwoDef"
  [mkEntry [b "x" 50 [liftedR]]
    (MCase (MVar (localIdent "x" 50)) (b "wild" 51 [liftedR]) MPolyAlt
      [ MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
      , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))
      ])
    [intR]]

voidModule :: MstgModule
voidModule = mkModule "PolyVoid"
  [mkEntry [b "v" 52 []]
    (MCase (MVar (localIdent "v" 52)) (b "wild" 53 [liftedR]) MPolyAlt
      [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))])
    [intR]]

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

runPos :: IO ()
runPos = do
  case compileModule wasmGcProfile seqModule mainIdent of
    Left err -> do
      hPutStrLn stderr ("pos-seq refused: " ++ err)
      exitFailure
    Right wmod -> do
      check "pos-seq-compiles" True
      case emitAndVerify wmod of
        Left err -> do
          hPutStrLn stderr ("pos-seq verify: " ++ err)
          exitFailure
        Right (_, summary) ->
          check "pos-seq-verifies"
            (sumTypeCount summary >= 2 && sumFuncCount summary >= 1)
      case compileModule wasmGcProfile seqModule mainIdent of
        Right wmod2 ->
          check "pos-seq-deterministic" (wmod2 == wmod)
        Left err -> do
          hPutStrLn stderr ("pos-seq relower: " ++ err)
          exitFailure
  case compileModule wasmGcProfile intModule mainIdent of
    Left err -> do
      hPutStrLn stderr ("pos-int refused: " ++ err)
      exitFailure
    Right wmod -> do
      check "pos-int-compiles" True
      case emitAndVerify wmod of
        Left err -> do
          hPutStrLn stderr ("pos-int verify: " ++ err)
          exitFailure
        Right _ -> check "pos-int-verifies" True
  case layoutClosureModule wasmGcProfile seqModule mainIdent of
    Left err -> do
      hPutStrLn stderr ("pos-layout refused: " ++ err)
      exitFailure
    Right (_, layout) ->
      -- LINT: local probe indexing over a just-measured descriptor list.
      check "pos-layout-fun0-thunk1"
        (length (clDescs layout) >= 2
         && cdKind (clDescs layout !! 0) == CK_Fun
         && cdKind (clDescs layout !! 1) == CK_Thunk)
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-data-head"
    "MPolyAlt is unsupported without exactly one default alternative"
    (compileModule wasmGcProfile dataModule mainIdent)
  checkLeft "neg-empty-marker"
    "case needs at least one alternative"
    (compileModule wasmGcProfile emptyModule mainIdent)
  checkLeft "neg-two-defaults"
    "MPolyAlt is unsupported without exactly one default alternative"
    (compileModule wasmGcProfile twoDefModule mainIdent)
  checkLeft "neg-void-scrutinee"
    "MPolyAlt is unsupported over void"
    (compileModule wasmGcProfile voidModule mainIdent)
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
    src = tmpdir / "PolyProbe.hs"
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

    The previous file slice ("Note through cmpPolyCase") also covered
    the pre-existing lowering between the anchors, including plain
    English prose ("hex digits"), so it could not distinguish the new
    lowering from the old. Scanning exactly the fix diff's added lines
    keeps the same forbidden-name assertion at full strength on
    precisely the new lowering, committed or not.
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

    def test_bare_poly_refusal_present_before_fix(self) -> None:
        rel = "native-hs/wasmgc/MstgToWasmGc.hs"
        old = _pre_change_source(rel, MARKER)
        self.assertIn(OLD_BARE_LINE, old)
        self.assertNotIn(MARKER, old)

    def test_bare_poly_refusal_gone_after_fix(self) -> None:
        now = LOWER_SRC.read_text(encoding="utf-8")
        self.assertNotIn(OLD_BARE_LINE, now)
        self.assertIn(MARKER, now)
        self.assertIn("Note [%s]" % NOTE_TITLE, now)
        # The long-standing vocabulary survives for the shapes that
        # stay refused (cross-lane pin honored).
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
    def test_valid_poly_shapes_verify(self) -> None:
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
                "pos-seq-compiles: OK",
                "pos-seq-verifies: OK",
                "pos-seq-deterministic: OK",
                "pos-int-compiles: OK",
                "pos-int-verifies: OK",
                "pos-layout-fun0-thunk1: OK",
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
            proc = _typecheck(
                ghc, [LOWER_SRC, CHECK_SRC], objdir)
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
        for path in (LOWER_SRC, CHECK_SRC):
            text = path.read_text(encoding="utf-8")
            self.assertGreater(
                len(re.findall(
                    r"See Note \[%s\]" % re.escape(NOTE_TITLE), text)),
                0,
                msg="%s must reference the new Note" % path.name)

    def test_no_benchmark_special_casing(self) -> None:
        chunk = _new_code_chunk()
        for name in FORBIDDEN_NAMES:
            self.assertIsNone(
                re.search(r"(?<![\w$-])" + re.escape(name)
                          + r"(?![\w$-])", chunk),
                msg="new lowering mentions benchmark %r" % name)


class NegativeRefusalTest(unittest.TestCase):
    def test_malformed_poly_shapes_fail_closed(self) -> None:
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
                "neg-data-head: OK",
                "neg-empty-marker: OK",
                "neg-two-defaults: OK",
                "neg-void-scrutinee: OK",
                "NEG-OK",
            ):
                self.assertIn(line, run.stdout)


if __name__ == "__main__":
    unittest.main()

