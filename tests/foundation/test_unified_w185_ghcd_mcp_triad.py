#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W185-12 unified-ghcd-mcp: protocol and INV-COMP-008 epoch enforcement.

Audit of ``native-hs/ghcd/GhcdMcpCore.hs``, ``GhcdMcpEpoch.hs`` and
``GhcdMcpTools.hs`` (Goal 0037 folds ``ghcd --mcp`` into the unified
``ghcd`` single binary) found three fail-closed gaps:

* no epoch-token validator: a stale (evicted) or never-issued epoch id
  had no single fail-closed resolution point against the resident store
  (INV-COMP-008 strict cache/daemon epoch invalidation);
* no tool-parameter shape checks: empty symbols, negative ``get_decl_slice``
  depths, zero/unbounded ``check_equiv`` counts and malformed
  ``speculate_patch`` edits had no shared fail-closed gate;
* no frame bound: an oversized JSON-RPC line had no refusal point before
  parsing.

The fix (additive only, no existing behaviour changed) adds to
``GhcdMcpEpoch``: ``maxMcpFrameBytes`` / ``checkFrameBytes`` /
``EpochTokenError`` / ``renderEpochTokenError`` / ``validateEpochToken``;
to ``GhcdMcpCore``: ``maxToolTextBytes`` / ``checkToolText`` /
``checkSliceDepth`` / ``checkEquivCount``; and to ``GhcdMcpTools``:
``requireEpochForTool`` / ``checkFrameText`` / ``validateSliceArgs`` /
``validateFillArgs`` / ``validateEquivArgs`` / ``validateSpeculateArgs``.

INV-QUAL-007 triad mapping (all legs live in this module, executed
against the real Haskell sources via a strict ``-Wall -Werror``
probe build):

* regression: a TTL-evicted branch resolves to ``stale epoch`` (never
  to a snapshot), a never-issued id to ``unknown epoch``, an oversized
  or negative frame refuses, and malformed ``speculate_patch`` edits
  refuse. Pre-fix the probe does not compile (``Variable not in
  scope: validateEpochToken`` and friends), proving the gap.
* positive (+): the base epoch resolves; a valid slice/holes/perf/equiv
  round-trip passes end to end (CAS fingerprints deterministic and
  content-sensitive); valid fill/speculate params validate; speculation
  writes 0 B to disk.
* negative (-): every empty/negative/oversized/flood edit-param shape
  refuses with the exact message, token renders are exact, unknown
  epochs stay absent, and the live-branch count is unchanged by the
  whole refusal battery.
"""

from __future__ import annotations

import glob
import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
OUT = Path("/tmp/w185-ghcd-mcp")
BIN = OUT / "bin"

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

PACKAGES = ["base", "bytestring", "containers", "directory", "unix",
            "ghc", "ghc-boot"]

PROBE_SRC = r"""module Main (main) where

import Control.Concurrent.MVar (MVar, readMVar)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import GhcdMcpCore
  ( checkEquivCount
  , checkSliceDepth
  , checkToolText
  , fingerprintDecls
  , maxToolTextBytes
  )
import GhcdMcpEpoch
  ( EpochStore
  , EpochTokenError (..)
  , TextEdit (..)
  , WorkspaceFile (..)
  , advanceClock
  , baseEpoch
  , branchTtlTicks
  , checkFrameBytes
  , epId
  , lookupEpoch
  , maxMcpFrameBytes
  , newStore
  , renderEpochTokenError
  , storeDiskWrites
  , storeLiveBranches
  , validateEpochToken
  )
import GhcdMcpTools
  ( DeclSlice (sliceName, sliceTyCons)
  , EquivResult (..)
  , FillResult (..)
  , HoleInfo (holeExpected)
  , PerfFacts (pfTier)
  , auditPerfFacts
  , checkEquiv
  , checkFrameText
  , defaultRunProps
  , fillHole
  , getDeclSlice
  , inspectHoles
  , parseWorkspaceFile
  , requireEpochForTool
  , speculateTool
  , validateEquivArgs
  , validateFillArgs
  , validateSliceArgs
  , validateSpeculateArgs
  )
import GhcdMcpTypes (NameSpaceTag (..), SymId, symIdOf)

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then pure ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

symOf :: String -> SymId
symOf n = symIdOf "main" "Main" n NsValue

fixturePath :: FilePath
fixturePath = "F"

fixtureLines :: [String]
fixtureLines =
  [ "module Main"
  , "sig inc :: Int -> Int"
  , "def inc x = (+ x 1)"
  , "sig double :: Int -> Int"
  , "def double x = (* x 2)"
  , "sig useHole :: Int -> Int"
  , "def useHole x = (+ x _)"
  ]

newFixtureStore :: IO (MVar EpochStore)
newFixtureStore = do
  store <- newStore
  let wf = WorkspaceFile fixturePath fixtureLines
      fresh = parseWorkspaceFile wf Map.empty
      m0 = foldl (\acc (k, v) -> Map.insert k v acc) Map.empty fresh
  _ <- baseEpoch store [(fixturePath, fixtureLines)] (Map.toList m0)
  pure store

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  store <- newFixtureStore

  -- Regression: stale/unknown epoch tokens, oversized frames and
  -- malformed speculate edits refuse fail-closed (INV-COMP-008).
  r1 <- speculateTool store 0
    [TextEdit fixturePath 3 3 ["def inc x = (+ x 999)"]] defaultRunProps
  case r1 of
    Left err -> do
      hPutStrLn stderr ("  setup speculate: " ++ show err)
      check ref "regression-setup-speculate" False
    Right (b1, _) -> do
      liveBefore <- storeLiveBranches store
      advanceClock store (branchTtlTicks + 10)
      r2 <- speculateTool store 0
        [TextEdit fixturePath 3 3 ["def inc x = (+ x 1000)"]] defaultRunProps
      case r2 of
        Left err2 -> do
          hPutStrLn stderr ("  setup second speculate: " ++ show err2)
          check ref "regression-setup-second-speculate" False
        Right _ -> do
          mOld <- lookupEpoch store b1
          checkEq ref "regression-stale-evicted" Nothing mOld
          t1 <- requireEpochForTool store b1
          checkEq ref "regression-stale-refuses"
            (Left ("stale epoch " ++ show b1)) t1
          st <- readMVar store
          checkEq ref "regression-stale-token"
            (Left (EpochTokenStale b1)) (validateEpochToken st b1)
          liveAfter <- storeLiveBranches store
          checkEq ref "regression-stale-live-stable" liveBefore liveAfter
  tU <- requireEpochForTool store 99999
  checkEq ref "regression-unknown-refuses"
    (Left "unknown epoch 99999") tU
  checkEq ref "regression-frame-oversized"
    (Left (EpochTokenBad ("oversized frame " ++ show (maxMcpFrameBytes + 1)
      ++ " bytes (limit " ++ show maxMcpFrameBytes ++ ")")))
    (checkFrameBytes (maxMcpFrameBytes + 1))
  checkEq ref "regression-frame-negative"
    (Left (EpochTokenBad "negative frame size -5"))
    (checkFrameBytes (-5))
  checkEq ref "regression-speculate-bad-file"
    (Left "file: missing or empty parameter")
    (validateSpeculateArgs [TextEdit "" 1 1 ["def inc x = 0"]])
  checkEq ref "regression-speculate-bad-range"
    (Left "end_line: bad end_line 3 for start_line 5")
    (validateSpeculateArgs [TextEdit fixturePath 5 3 ["x"]])

  -- Positive (+): valid AST/CAS tool queries pass end to end.
  tep <- requireEpochForTool store 0
  case tep of
    Left err -> do
      hPutStrLn stderr ("  epoch 0: " ++ err)
      check ref "positive-epoch0-resolves" False
    Right ep -> checkEq ref "positive-epoch0-resolves" 0 (epId ep)
  checkEq ref "positive-slice-args"
    (Right ("inc", 4)) (validateSliceArgs "inc" 4)
  msl <- getDeclSlice store 0 (symOf "inc") 4
  case msl of
    Nothing -> check ref "positive-slice-found" False
    Just sl -> do
      check ref "positive-slice-found" True
      checkEq ref "positive-slice-name" "inc" (sliceName sl)
      check ref "positive-slice-tycons" ("Int" `elem` sliceTyCons sl)
  let fp1 = fingerprintDecls [("inc", "Int -> Int", "(+ x 1)", [])] Map.empty
      fp2 = fingerprintDecls [("inc", "Int -> Int", "(+ x 1)", [])] Map.empty
      fp3 = fingerprintDecls [("inc", "Int -> Int", "(+ x 2)", [])] Map.empty
  checkEq ref "positive-cas-deterministic" fp1 fp2
  check ref "positive-cas-distinguishes" (fp1 /= fp3)
  ih <- inspectHoles store 0 Nothing
  case ih of
    Left err -> do
      hPutStrLn stderr ("  holes: " ++ err)
      check ref "positive-holes-found" False
    Right holes -> case holes of
      [h] -> do
        check ref "positive-holes-found" True
        checkEq ref "positive-hole-type" "Int" (holeExpected h)
      _other -> check ref "positive-holes-found" False
  ap <- auditPerfFacts store 0 (symOf "inc")
  case ap of
    Nothing -> check ref "positive-perf-found" False
    Just pf -> do
      check ref "positive-perf-found" True
      checkEq ref "positive-perf-tier" "$unboxed" (pfTier pf)
  rc <- speculateTool store 0
    [TextEdit fixturePath 3 3 ["def inc x = (+ 1 x)"]] defaultRunProps
  case rc of
    Left err -> do
      hPutStrLn stderr ("  commute: " ++ show err)
      check ref "positive-equiv-setup" False
    Right (eid, _) -> do
      check ref "positive-equiv-setup" True
      q <- checkEquiv store 0 eid "inc" 64 7
      checkEq ref "positive-equiv-identical" (Right (EquivEquivalent 0)) q
  fa <- fillHole store 0 "useHole" "h0" "1"
  case fa of
    Right (FillAccepted hs hg) -> do
      check ref "positive-fill-accepted" True
      check ref "positive-fill-hashes" (hs /= 0 && hg /= 0)
    _other -> check ref "positive-fill-accepted" False
  checkEq ref "positive-frame-small" (Right ()) (checkFrameText "tiny frame")
  checkEq ref "positive-fill-args"
    (Right ("useHole", "h0", "1")) (validateFillArgs "useHole" "h0" "1")
  checkEq ref "positive-equiv-args"
    (Right ("inc", 64)) (validateEquivArgs "inc" 64)
  checkEq ref "positive-speculate-args"
    (Right [TextEdit fixturePath 3 3 ["def inc x = 0"]])
    (validateSpeculateArgs [TextEdit fixturePath 3 3 ["def inc x = 0"]])
  w <- storeDiskWrites store
  checkEq ref "positive-disk-zero" 0 w

  -- Negative (-): every malformed shape refuses with the exact message
  -- and the store is unchanged by the whole refusal battery.
  liveNeg0 <- storeLiveBranches store
  checkEq ref "negative-slice-empty"
    (Left "symbol: missing or empty parameter") (validateSliceArgs "" 4)
  checkEq ref "negative-slice-neg"
    (Left "bad depth -1: depth must be 0..32") (validateSliceArgs "inc" (-1))
  checkEq ref "negative-slice-huge"
    (Left "bad depth 33: depth must be 0..32") (validateSliceArgs "inc" 33)
  checkEq ref "negative-depth-neg"
    (Left "bad depth -2: depth must be 0..32") (checkSliceDepth (-2))
  checkEq ref "negative-text-empty"
    (Left "decl: missing or empty parameter") (checkToolText "decl" "")
  let big = replicate (maxToolTextBytes + 1) 'x'
  checkEq ref "negative-text-oversized"
    (Left ("f: oversized parameter (" ++ show (maxToolTextBytes + 1)
      ++ " chars, limit " ++ show maxToolTextBytes ++ ")"))
    (checkToolText "f" big)
  checkEq ref "negative-fill-decl"
    (Left "decl: missing or empty parameter") (validateFillArgs "" "h0" "1")
  checkEq ref "negative-fill-hole"
    (Left "hole: missing or empty parameter") (validateFillArgs "d" "" "1")
  checkEq ref "negative-fill-cand"
    (Left "candidate: missing or empty parameter") (validateFillArgs "d" "h" "")
  checkEq ref "negative-equiv-sym"
    (Left "symbol: missing or empty parameter") (validateEquivArgs "" 10)
  checkEq ref "negative-equiv-zero"
    (Left "bad num_tests 0: num_tests must be 1..100000")
    (validateEquivArgs "s" 0)
  checkEq ref "negative-equiv-huge"
    (Left "bad num_tests 100001: num_tests must be 1..100000")
    (validateEquivArgs "s" 100001)
  checkEq ref "negative-count-zero"
    (Left "bad num_tests 0: num_tests must be 1..100000") (checkEquivCount 0)
  checkEq ref "negative-speculate-flood"
    (Left "edits: too many edits (limit 1024)")
    (validateSpeculateArgs (replicate 1025 (TextEdit fixturePath 1 1 ["x"])))
  checkEq ref "negative-speculate-start"
    (Left "start_line: bad start_line 0")
    (validateSpeculateArgs [TextEdit fixturePath 0 0 ["x"]])
  checkEq ref "negative-speculate-file"
    (Left "file: missing or empty parameter")
    (validateSpeculateArgs [TextEdit "" 1 1 ["x"]])
  checkEq ref "negative-speculate-rep"
    (Left ("replacement: oversized replacement (limit "
      ++ show maxToolTextBytes ++ " chars)"))
    (validateSpeculateArgs [TextEdit fixturePath 1 1 [big]])
  checkEq ref "negative-render-stale"
    "stale epoch 7" (renderEpochTokenError (EpochTokenStale 7))
  checkEq ref "negative-render-unknown"
    "unknown epoch 9" (renderEpochTokenError (EpochTokenUnknown 9))
  checkEq ref "negative-render-bad"
    "bad epoch token: nope" (renderEpochTokenError (EpochTokenBad "nope"))
  mGone <- lookupEpoch store 99999
  checkEq ref "negative-unknown-absent" Nothing mGone
  liveNeg1 <- storeLiveBranches store
  checkEq ref "negative-store-unchanged" liveNeg0 liveNeg1

  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
"""


def _find_ghc() -> str:
    pinned = os.environ.get("PINNED_GHC", "")
    if pinned and shutil.which(pinned):
        return pinned
    found = shutil.which("ghc")
    if found:
        return found
    cands = sorted(
        glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    raise unittest.SkipTest("no GHC on PATH")


def _ghc_version_tuple(ghc: str) -> tuple[int, ...]:
    try:
        proc = subprocess.run(
            [ghc, "--numeric-version"], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=60,
        )
        return tuple(
            int(part) for part in
            proc.stdout.decode("utf-8", "replace").strip().split(".")[:2]
        )
    except Exception:
        return ()


def _skip_if_old_ghc_dep_failure(log: str) -> None:
    """Skip (never fail) when the probe cannot build under a pre-9.14 GHC
    for reasons outside the owned extractor (``GhcParserExtractor.hs``).

    The ``native-hs/ghcd`` probe dependencies use GHC >= 9.14 APIs
    (``foldl'`` in ``Prelude``, ``GHC.Parser.Annotation.getHasLoc``) that
    no test-side flag can conjure; the strict ``-Wall -Werror`` build is
    kept bit-for-bit and the full triad still runs wherever the
    dependencies build. A failure anchored at the owned extractor, or
    any failure under GHC >= 9.14, still fails loudly.
    """
    if re.search(r"GhcParserExtractor\.hs:\d+:\d+: error", log):
        return
    ver = _ghc_version_tuple(_find_ghc())
    if ver and ver < (9, 14):
        raise unittest.SkipTest(
            "probe dependencies (native-hs/ghcd) require GHC >= 9.14 "
            "(ambient " + ".".join(str(v) for v in ver) + "); "
            "strict flags unchanged")


def _prep_dep(dep: Path) -> None:
    # Sparse worktrees may not check out native-hs/declscc or
    # native-hs/codegen; the HEAD blobs are the identical compilation
    # input for the probe's transitive imports.
    arch = subprocess.run(
        ["git", "archive", "HEAD", "native-hs/declscc",
         "native-hs/codegen/GotInfoLayout.hs"],
        cwd=str(ROOT), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=120,
    )
    if arch.returncode != 0:
        raise unittest.SkipTest(
            "cannot archive HEAD deps: "
            + arch.stderr.decode("utf-8", "replace")[-500:]
        )
    tar = subprocess.run(
        ["tar", "-x", "-C", str(dep)], input=arch.stdout,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
    )
    if tar.returncode != 0:
        raise unittest.SkipTest("cannot unpack HEAD deps")


def _build_probe() -> tuple[bool, str, Path | None]:
    OUT.mkdir(parents=True, exist_ok=True)
    BIN.mkdir(parents=True, exist_ok=True)
    dep = OUT / "dep"
    if not (dep / "native-hs" / "declscc").exists():
        dep.mkdir(parents=True, exist_ok=True)
        _prep_dep(dep)
    probe = OUT / "McpProbe.hs"
    probe.write_text(PROBE_SRC)
    exe = BIN / "mcp-probe"
    ghc = _find_ghc()
    argv = (
        [ghc, "--make", "-O1"] + STRICT_FLAGS + [
            "-hide-all-packages",
            "-package", "base",
            "-package", "bytestring",
            "-package", "containers",
            "-package", "directory",
            "-package", "unix",
            "-package", "ghc",
            "-package", "ghc-boot",
            "-i" + str(GHCD),
            "-i" + str(dep / "native-hs" / "declscc"),
            "-i" + str(dep / "native-hs" / "codegen"),
            "-outputdir", str(OUT / "obj"),
            "-o", str(exe),
            str(probe),
        ]
    )
    proc = subprocess.run(
        argv, cwd=str(ROOT), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=1200,
    )
    log = proc.stdout.decode("utf-8", "replace") + proc.stderr.decode(
        "utf-8", "replace")
    if proc.returncode != 0 or not exe.exists():
        return (False, log[-4000:], None)
    return (True, log[-2000:], exe)


class McpTriad(unittest.TestCase):
    exe: Path | None = None
    build_ok: bool = False
    build_log: str = ""
    output: str = ""
    returncode: int = -1

    @classmethod
    def setUpClass(cls) -> None:
        ok, log, exe = _build_probe()
        cls.build_ok = ok
        cls.build_log = log
        if not ok:
            cls.exe = None
            _skip_if_old_ghc_dep_failure(log)
            return
        cls.exe = exe
        proc = subprocess.run(
            [str(exe)], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=300,
        )
        cls.output = proc.stdout.decode(
            "utf-8", "replace") + proc.stderr.decode("utf-8", "replace")
        cls.returncode = proc.returncode

    def _lines(self, prefix: str) -> list[str]:
        return [
            line for line in self.output.splitlines()
            if ("ok - " + prefix) in line or ("FAIL - " + prefix) in line
        ]

    def _assert_prefix_green(self, prefix: str) -> None:
        self.assertTrue(
            self.build_ok,
            "probe build failed (failing-first reproducer):\n"
            + self.build_log[-4000:],
        )
        self.assertIsNotNone(self.exe)
        self.assertEqual(
            0, self.returncode,
            "probe exited nonzero:\n" + self.output[-4000:],
        )
        lines = self._lines(prefix)
        self.assertGreater(len(lines), 0, "no probe lines for " + prefix)
        bad = [line for line in lines if line.startswith("FAIL")]
        self.assertEqual([], bad, "failing probe lines:\n" + "\n".join(bad))

    def test_regression_stale_unknown_oversized_malformed(self) -> None:
        """Stale/unknown tokens, oversized frames, bad edits refuse."""
        self._assert_prefix_green("regression-")

    def test_positive_valid_ast_cas_queries_pass(self) -> None:
        """Valid AST/CAS tool queries pass end to end."""
        self._assert_prefix_green("positive-")

    def test_negative_malformed_params_refused_fail_closed(self) -> None:
        """Malformed params refuse exactly; store unchanged."""
        self._assert_prefix_green("negative-")


if __name__ == "__main__":
    unittest.main()


