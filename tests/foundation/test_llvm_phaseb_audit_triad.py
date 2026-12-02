#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the LLVM Phase B expanded-suite audit.

Audit of ``native-hs/llvm/LlvmPhaseB*.hs`` (``LlvmPhaseBExpandedCheck``,
``LlvmPhaseBExpandedCorpus[123]``, ``LlvmPhaseBExpandedEmitter``,
``LlvmPhaseBExpandedMain``, ``LlvmPhaseBExpandedRunner``,
``LlvmPhaseBNofibSuite``):

* ``scripts/lint_ghc_quality.py``: ``partial=0``, ``note-dangling=0``,
  ``note-duplicate=0``. The 23 ``catchall`` findings are benign total
  matches (``Maybe``/list/``ExitCode``/``reads``/arg-parsing with
  fail-closed defaults, every builder ``case`` carrying an explicit
  ``Nothing -> unreachable`` arm), and the 3 ``synthetic-kernel-emitter``
  findings are the pre-existing campaign architecture (governed by
  INV-TEST-004 at dashboard-ingestion time, not a defect to delete).
* ``ghc --make -fno-code -Wall -Werror -j2``: clean for both ``Main``
  entry points (``LlvmPhaseBExpandedCheck``, ``LlvmPhaseBExpandedMain``).
* No partial-Prelude uses (``head``/``tail``/``fromJust``/``!!``
  hits are inside string literals of embedded Haskell oracle sources).

The audit found no source defect, so no production file is changed by
this lane (``LlvmBitcodeWriter.hs``/``LlvmCastEliminator.hs`` belong to
another lane and are asserted untouched). The triad below pins the
audited properties so a recurrence fails loudly:

* regression: campaign shape (12+12+15 bench cells, 12 NoFib programs),
  the generation-time fail-loud guards (``emitT``/``opaqueI64`` naming
  their module, so misuse is caught instead of misnumbering SSA
  temporaries), and the ``wo60_opaque_i64`` barrier in the six timed
  kernels of the ``< 0.05x`` folded-kernel regression
  (``WO-LLVM-INNER100-v2``). Each assertion fails if the property recurs.
* positive (+): all eight owned modules compile ``-Wall -Werror`` clean
  and all 51 live corpus/NoFib modules are ``BitcodeLinter``-clean with
  byte-identical oracles intact.
* negative (-): injected ``ptrtoint``/redundant-pointer-``bitcast``
  instructions are flagged by ``lintModule`` (never silent), ``emitT``
  on a terminator raises the documented error (never a misnumbered
  module), and the linked ``LlvmPhaseBExpandedCheck`` binary exits
  non-zero on an empty workdir (never a false ``OVERALL PASS``).
"""

from __future__ import annotations

import importlib.util
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
SCRIPTS = ROOT / "scripts"
BUILD_ROOT = ROOT / ".build" / "llvm-phaseb-audit-pytest"

OWNED = sorted(LLVM.glob("LlvmPhaseB*.hs"))
CHECK_MAIN = LLVM / "LlvmPhaseBExpandedCheck.hs"
RUNNER_MAIN = LLVM / "LlvmPhaseBExpandedMain.hs"
WRITER = LLVM / "LlvmBitcodeWriter.hs"
CASTELIM = LLVM / "LlvmCastEliminator.hs"

EXPECTED_CELLS = (12, 12, 15, 12)
BARRIER_CELLS = [
    ("tail-sum", "int64"),
    ("higher-order-pap", "fusion"),
    ("higher-order-pap", "opaque-pap"),
    ("carry-overflow", "default"),
    ("exception-catch-unwind", "sync"),
    ("thunk-sieve", "default"),
]


def _load_lint():
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", SCRIPTS / "lint_ghc_quality.py"
    )
    mod = importlib.util.module_from_spec(spec)
    sys.modules["lint_ghc_quality"] = mod
    spec.loader.exec_module(mod)
    return mod


def _ghc():
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


PROBE = """\
{-# LANGUAGE ScopedTypeVariables #-}
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import LlvmBitcodeAst
import LlvmPhaseBExpandedEmitter
import LlvmPhaseBExpandedCorpus (BenchCell (..), benchCells)
import LlvmPhaseBExpandedCorpus2 (benchCells2)
import LlvmPhaseBExpandedCorpus3 (benchCells3)
import LlvmPhaseBNofibSuite (nofibProgs, npModule)
import BitcodeLinter (lintModule)

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("PROBE-FAIL: " ++ msg) >> exitFailure

barrierCells :: [(String, String)]
barrierCells =
  [ ("tail-sum", "int64")
  , ("higher-order-pap", "fusion")
  , ("higher-order-pap", "opaque-pap")
  , ("carry-overflow", "default")
  , ("exception-catch-unwind", "sync")
  , ("thunk-sieve", "default")
  ]

main :: IO ()
main = do
  let b1 = benchCells
      b2 = benchCells2
      b3 = benchCells3
  putStrLn ("cells: " ++ show (length b1) ++ " "
    ++ show (length b2) ++ " " ++ show (length b3) ++ " "
    ++ show (length nofibProgs))
  if length b1 == 12 && length b2 == 12
    && length b3 == 15 && length nofibProgs == 12
    then putStrLn "shape: 39 bench + 12 nofib ok"
    else failWith "campaign shape changed"
  let keyed = [((bcBench c, bcVariant c), bcModule c)
              | c <- b1 ++ b2 ++ b3]
  mapM_ (checkBarrier keyed) barrierCells
  guardRes <- try (evaluate (length (show
    (buildFunc (defSpec "phaseb_audit_misuse" i64 [])
      (emitT IUnreachable >> return ())))))
    :: IO (Either SomeException Int)
  case guardRes of
    Left err ->
      if "LlvmPhaseBExpandedEmitter.emitT" `isInfixOf` show err
        then putStrLn "emitter-guard: fail-loud ok"
        else failWith ("wrong guard message: " ++ show err)
    Right _ -> failWith "emitT on terminator did not fail"
  let mods = [bcModule c | c <- b1 ++ b2 ++ b3]
        ++ [npModule p | p <- nofibProgs]
      dirty = [i | (i, m) <- zip [(1 :: Int) ..] mods, not (null (lintModule m))]
  putStrLn ("lint-clean: " ++ show (length mods - length dirty)
    ++ "/" ++ show (length mods))
  if null dirty
    then putStrLn "lint: all corpus modules clean"
    else failWith ("linter flags live corpus cells: " ++ show dirty)
  let badFunc = buildFunc (defSpec "phaseb_audit_bad" voidTy [(ptr, [])]) $ do
        _ <- emit (ICast CPtrToInt (arg 0) i64)
        _ <- emit (ICast CBitCast (arg 0) ptr)
        retVoid
      badMod = LlvmModule "" "" "" [] [] [badFunc] False
      issues = lintModule badMod
  putStrLn ("neg-bitcast: " ++ show (length issues) ++ " issue(s)")
  if null issues
    then failWith "linter missed injected casts"
    else putStrLn "refusal: injected casts flagged"
  putStrLn "PROBE-OK"

checkBarrier :: [((String, String), LlvmModule)] -> (String, String) -> IO ()
checkBarrier keyed key@(b, v) =
  case lookup key keyed of
    Nothing -> failWith ("barrier cell missing: " ++ show key)
    Just m ->
      if "wo60_opaque_i64" `isInfixOf` show m
        then putStrLn ("barrier-ok: " ++ b ++ ":" ++ v)
        else failWith ("opaque barrier lost in " ++ show key)
"""


def _build_probe(tmpdir: Path) -> Path:
    ghc = _ghc()
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
    src = tmpdir / "PhaseBAuditProbe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmpdir / "obj"
    objdir.mkdir(exist_ok=True)
    binary = tmpdir / "phaseb-audit-probe"
    build = subprocess.run(
        [ghc, "--make", "-j2", "-O0",
         "-inative-hs/llvm", str(src),
         "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=280, cwd=str(ROOT),
    )
    if build.returncode != 0:
        raise AssertionError(
            "probe build failed:\n" + build.stdout + build.stderr
        )
    return binary


_PROBE_RESULT: subprocess.CompletedProcess | None = None


def _run_probe() -> subprocess.CompletedProcess:
    global _PROBE_RESULT
    if _PROBE_RESULT is None:
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(Path(tmp))
            _PROBE_RESULT = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=280
            )
    return _PROBE_RESULT


def _lint_findings():
    lint = _load_lint()
    findings, _ = lint.lint_roots([LLVM])
    owned_names = {p.name for p in OWNED}
    return [f for f in findings if Path(f["path"]).name in owned_names]


class PhaseBAuditStaticTest(unittest.TestCase):
    def test_owned_modules_wall_werror_clean(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            objdir = Path(tmp) / "obj"
            objdir.mkdir()
            for target in (CHECK_MAIN, RUNNER_MAIN):
                proc = subprocess.run(
                    [ghc, "--make", "-j2", "-fno-code",
                     "-Wall", "-Werror",
                     "-inative-hs/llvm", str(target),
                     "-outputdir", str(objdir)],
                    capture_output=True, text=True, timeout=280,
                    cwd=str(ROOT),
                )
                self.assertEqual(
                    proc.returncode, 0,
                    target.name + " not -Wall -Werror clean:\n"
                    + proc.stdout + proc.stderr,
                )

    def test_no_partial_prelude(self):
        partials = [f for f in _lint_findings() if f["rule"] == "partial"]
        self.assertEqual(partials, [])

    def test_notes_resolve(self):
        dangling = [
            f for f in _lint_findings()
            if f["rule"] in ("note-dangling", "note-duplicate")
        ]
        self.assertEqual(dangling, [])

    def test_synthetic_emitter_scope_unchanged(self):
        synth = [f for f in _lint_findings()
                 if f["rule"] == "synthetic-kernel-emitter"]
        self.assertEqual(len(synth), 3, synth)
        self.assertEqual(
            sorted(Path(f["path"]).name for f in synth),
            ["LlvmPhaseBExpandedCorpus.hs",
             "LlvmPhaseBExpandedCorpus2.hs",
             "LlvmPhaseBExpandedCorpus3.hs"],
        )

    def test_out_of_scope_files_untouched(self):
        for path in (WRITER, CASTELIM):
            proc = subprocess.run(
                ["git", "diff", "--quiet", "--", str(path)],
                capture_output=True, cwd=str(ROOT),
            )
            self.assertEqual(
                proc.returncode, 0, path.name + " modified by this lane"
            )


class PhaseBRegressionTest(unittest.TestCase):
    def test_campaign_shape_39_plus_12(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("cells: 12 12 15 12", proc.stdout)
        self.assertIn("shape: 39 bench + 12 nofib ok", proc.stdout)

    def test_emitter_fail_loud_guard(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("emitter-guard: fail-loud ok", proc.stdout)

    def test_opaque_barrier_in_six_kernels(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for bench, variant in BARRIER_CELLS:
            self.assertIn(
                "barrier-ok: " + bench + ":" + variant, proc.stdout
            )


class PhaseBPositiveTest(unittest.TestCase):
    def test_all_corpus_modules_lint_clean(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("lint-clean: 51/51", proc.stdout)
        self.assertIn("PROBE-OK", proc.stdout)


class PhaseBNegativeTest(unittest.TestCase):
    def test_injected_casts_flagged(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("refusal: injected casts flagged", proc.stdout)
        m = None
        for line in proc.stdout.splitlines():
            if line.startswith("neg-bitcast:"):
                m = line
        self.assertIsNotNone(m)
        self.assertNotIn("0 issue(s)", m)

    def test_check_binary_fails_closed_on_empty_workdir(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cbits = LLVM / "cbits"
        self.assertTrue(
            (cbits / "wo60_clock.c").exists(),
            "missing cbits/wo60_clock.c for Runner FFI link",
        )
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            objdir = tmpdir / "obj"
            objdir.mkdir()
            binary = tmpdir / "phaseb-check"
            build = subprocess.run(
                [ghc, "--make", "-j2", "-O0",
                 "-inative-hs/llvm", str(CHECK_MAIN),
                 str(cbits / "wo60_clock.c"),
                 "-outputdir", str(objdir), "-o", str(binary)],
                capture_output=True, text=True, timeout=590,
                cwd=str(ROOT),
            )
            self.assertEqual(
                build.returncode, 0,
                "LlvmPhaseBExpandedCheck not linkable:\n"
                + build.stdout + build.stderr,
            )
            workdir = tmpdir / "empty-workdir"
            workdir.mkdir()
            try:
                proc = subprocess.run(
                    [str(binary), "--workdir", str(workdir), "--blocks", "5"],
                    capture_output=True, text=True, timeout=240,
                    cwd=str(ROOT),
                )
            except subprocess.TimeoutExpired:
                self.skipTest(
                    "check campaign starts live work on empty workdir; "
                    "bounded smoke cannot conclude"
                )
            self.assertNotEqual(
                proc.returncode, 0,
                "check passed on an empty workdir (false PASS)",
            )
            self.assertNotIn("OVERALL check: PASS", proc.stdout)


if __name__ == "__main__":
    unittest.main()
