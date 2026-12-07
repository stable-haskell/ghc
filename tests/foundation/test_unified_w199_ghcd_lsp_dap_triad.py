#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for unified ghcd LSP+DAP epoch gate (w200-06 / w199).

Audit of ``native-hs/ghcd/DapRuntimeGate.hs``, ``GhcdDapEngine.hs``,
``IncrementalChecker.hs`` and ``LspServer.hs`` for strict
``-Wall -Werror -Wcompat`` totality, GHC 9.8.4 + 9.14 compat (the
``import qualified Data.List (foldl')`` idiom) and INV-COMP-008
fail-closed epoch / stale-session refusal. Findings, all in
``LspServer.hs`` unless noted:

* ``workspaceApplyWatchedDelta`` folded its batch with lazy Prelude
  ``foldl``: the one strictness gap across the four owned modules
  (``IncrementalChecker`` and ``GreenCst`` already use the qualified
  ``Data.List.foldl'`` idiom). Fixed to ``Data.List.foldl'`` with the
  qualified import, output-identical, no message changed.
* DAP epoch pins (``attachAtGeneration`` /
  ``setBreakpointsAtGeneration`` + gate ``runAttach`` / ``runSetBpAt``),
  LSP generation guards (``workspaceDefinitionRangesGen`` /
  ``workspaceReferencesGen`` / ``workspaceSymbolSearchGen``), and the
  checker/LSP toolchain-bound keys (``epochFingerprint`` /
  ``diagCacheKey`` / ``isDiagCacheStale`` and ``diagCacheKeyOf`` /
  ``isDiagCacheStaleFor``) already refuse stale generations fail-closed
  with sessions untouched; the probe pins that so it cannot regress.

INV-QUAL-007 triad mapping (all legs live in this module, executed
against the real Haskell sources via a strict ``-Wall -Werror``
probe build):

* regression: stale-generation LSP definition/references/symbol
  queries, stale DAP attach/breakpoints, negative ``seq``, and an
  edit that bumps the workspace epoch so the pre-edit pin goes stale
  all refuse with sessions/digests unchanged. Pre-fix the probe still
  builds (the gap was strictness, not a missing symbol); the
  ``test_source_pins_*`` leg pins the ``foldl'`` wiring instead.
* positive (+): current-generation LSP definition/references/symbol
  search serve end to end (including after the epoch bump),
  toolchain-bound diagnostic keys agree and accept fresh entries,
  DAP attach/breakpoints install at the current generation, and the
  gate wrappers agree verbatim.
* negative (-): bad generations, empty sources, bad lines, empty
  queries, non-positive caps, unknown files, negative seq/thread/
  frame/reference ids, and tampered/truncated/empty cache keys all
  refuse fail-closed with digests unchanged.

Harness: GHC resolves via ``shutil.which("ghc")`` only, the probe
builds with ``-outputdir`` under a ``tempfile`` temporary directory,
link steps carry ``-optl-lcrypto`` on Linux (OS SHA-256), and the
suite asserts zero ``.hi``/``.o`` products under ``native-hs/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"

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

PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
]

PROBE_SRC = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DapRuntimeGate
  ( GateAction (..)
  , newGate
  , runAction
  , runAttach
  , runSetBpAt
  , sessionDigest
  )
import GhcdDapEngine
  ( DapRequest (..)
  , DapResponse (..)
  , attachAtGeneration
  , dispatch
  , livePausedSession
  , sessBreakpoints
  , setBreakpointsAtGeneration
  , setGeneration
  , validateFrameId
  , validateSeq
  , validateThreadId
  )
import GhcdDapJson (Json (..))
import IncrementalChecker
  ( Decl (..)
  , SigStatus (..)
  , diagCacheKey
  , epochFingerprint
  , isDiagCacheStale
  )
import LspServer
  ( diagCacheKeyOf
  , emptyWorkspace
  , isDiagCacheStaleFor
  , workspaceAddFile
  , workspaceApplyIncrementalEdit
  , workspaceDefinitionRangesGen
  , workspaceEpoch
  , workspaceReferencesGen
  , workspaceSymbolSearchGen
  )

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
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

isOk :: DapResponse -> Bool
isOk (RespOk _) = True
isOk _ = False

mkDecl :: String -> Maybe String -> String -> Decl
mkDecl name sig body = Decl
  { declName = name
  , declSig = sig
  , declSigStatus = SigComplete
  , declKindElab = True
  , declBody = body
  , declFixity = Nothing
  , declFootprint = []
  , declIsHeader = False
  , declIsInstance = False
  , declCompleteOnly = False
  }

miniSrc :: String
miniSrc = unlines
  [ "module Mini where"
  , ""
  , "foo :: Int"
  , "foo = 1"
  , ""
  , "bar :: Int"
  , "bar = foo"
  ]

miniDecls :: [Decl]
miniDecls =
  [ mkDecl "foo" (Just "Int") "1"
  , mkDecl "bar" (Just "Int") "foo"
  ]

miniCalls :: [(String, String)]
miniCalls = [("bar", "foo")]

staleMsg :: Int -> Int -> String
staleMsg known cur =
  "stale generation " ++ show known ++ " (current " ++ show cur ++ ")"

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  let s0 = livePausedSession
      s7 = setGeneration s0 7
      ws0 = workspaceAddFile emptyWorkspace 1 miniSrc [] miniDecls miniCalls []
      e0 = workspaceEpoch ws0
      rtsA = "rts-9.8.4-sha256-aaa"
      rtsB = "rts-9.14.1-sha256-bbb"
      casA = "pkg-cas-schema7-aaa"
      casB = "pkg-cas-schema7-bbb"
      itemsAB = [("1", 10, "hole: x"), ("1", 20, "warn: y")]
      itemsBA = [("1", 20, "warn: y"), ("1", 10, "hole: x")]
      witems = [(1, 10, "hole: x")]

  -- Regression: stale generations refuse with sessions unchanged.
  checkEq ref "regression-lsp-def-stale"
    (Left (staleMsg (e0 + 1) e0))
    (workspaceDefinitionRangesGen ws0 (e0 + 1) 1 7 7)
  checkEq ref "regression-lsp-ref-stale"
    (Left (staleMsg (e0 + 1) e0))
    (workspaceReferencesGen ws0 (e0 + 1) 1 7 7 True)
  checkEq ref "regression-lsp-sym-stale"
    (Left (staleMsg (e0 + 1) e0))
    (workspaceSymbolSearchGen ws0 (e0 + 1) "bar" 10)
  let (sStale, rStale) = attachAtGeneration s7 3
  checkEq ref "regression-dap-attach-stale"
    (RespError (staleMsg 3 7)) rStale
  check ref "regression-dap-attach-stale-untouched" (sStale == s7)
  let (sStaleBp, rStaleBp) = setBreakpointsAtGeneration s7 "A.hs" [9] 3
  checkEq ref "regression-dap-setbp-stale"
    (RespError (staleMsg 3 7)) rStaleBp
  check ref "regression-dap-setbp-stale-untouched" (sStaleBp == s7)
  checkEq ref "regression-seq-negative-refuses"
    (Left "bad seq -1" :: Either String Int) (validateSeq (-1))
  case workspaceApplyIncrementalEdit ws0 1 7 7 7 7 ["bar = foo"] of
    Left err -> check ref ("regression-edit-applies: " ++ err) False
    Right (_dirty, ws1) -> do
      let e1 = workspaceEpoch ws1
      checkEq ref "regression-edit-bumps-epoch" (e0 + 1) e1
      checkEq ref "regression-old-pin-stale-after-edit"
        (Left (staleMsg e0 e1))
        (workspaceDefinitionRangesGen ws1 e0 1 7 7)
      checkEq ref "regression-old-sym-pin-stale-after-edit"
        (Left (staleMsg e0 e1))
        (workspaceSymbolSearchGen ws1 e0 "bar" 10)

  -- Positive (+): current-generation queries serve end to end.
  -- foo has both a type signature (line 3) and binding (line 4) in file 1.
  case workspaceDefinitionRangesGen ws0 e0 1 7 7 of
    Right locs -> do
      check ref "positive-lsp-def-current" (not (null locs))
      checkEq ref "positive-lsp-def-file" [1, 1] [f | (f, _, _, _, _) <- locs]
    Left err -> check ref ("positive-lsp-def-current: " ++ err) False
  case workspaceReferencesGen ws0 e0 1 7 7 True of
    Right locs -> check ref "positive-lsp-ref-current" (not (null locs))
    Left err -> check ref ("positive-lsp-ref-current: " ++ err) False
  case workspaceSymbolSearchGen ws0 e0 "bar" 10 of
    Right hits -> check ref "positive-lsp-sym-current" (not (null hits))
    Left err -> check ref ("positive-lsp-sym-current: " ++ err) False
  check ref "positive-lsp-cache-key-agrees"
    (diagCacheKeyOf e0 rtsA casA witems == diagCacheKey e0 rtsA casA [("1", 10, "hole: x")])
  check ref "positive-lsp-cache-fresh-accepted"
    (not (isDiagCacheStaleFor (diagCacheKeyOf e0 rtsA casA witems) e0 rtsA casA witems))
  check ref "positive-checker-fp-deterministic"
    (epochFingerprint 3 rtsA casA == epochFingerprint 3 rtsA casA)
  check ref "positive-checker-diagkey-order-insensitive"
    (diagCacheKey 3 rtsA casA itemsAB == diagCacheKey 3 rtsA casA itemsBA)
  check ref "positive-checker-fresh-accepted"
    (not (isDiagCacheStale (diagCacheKey 3 rtsA casA itemsAB) 3 rtsA casA itemsAB))
  let (sAtt, rAtt) = attachAtGeneration s7 7
  check ref "positive-dap-attach-ok" (isOk rAtt)
  checkEq ref "positive-dap-attach-generation"
    (RespOk (JObj [("attached", JBool True), ("threadId", JNum 1), ("generation", JNum 7)]))
    rAtt
  let (_, rSt) = dispatch sAtt (ReqStackTrace 1)
  check ref "positive-dap-attach-parked" (isOk rSt)
  let (sBp, rBp) = setBreakpointsAtGeneration s7 "Main.hs" [9] 7
  check ref "positive-dap-setbp-ok" (isOk rBp)
  checkEq ref "positive-dap-setbp-lines" [9]
    (maybe [] id (lookup "Main.hs" (sessBreakpoints sBp)))
  checkEq ref "positive-seq-ok"
    (Right 4 :: Either String Int) (validateSeq 4)
  checkEq ref "positive-thread-ok"
    (Right 1 :: Either String Int) (validateThreadId 1)
  checkEq ref "positive-frame-ok"
    (Right 2 :: Either String Int) (validateFrameId 2)
  gPos <- newGate s7
  rGAtt <- runAttach gPos 7
  check ref "positive-gate-attach-ok" (isOk rGAtt)
  rGBp <- runSetBpAt gPos "Main.hs" [9] 7
  check ref "positive-gate-setbp-ok" (isOk rGBp)

  -- Negative (-): malformed inputs refuse fail-closed, digests stable.
  let (sBad, rBad) = attachAtGeneration s7 (-1)
  checkEq ref "negative-dap-attach-bad-gen"
    (RespError "bad generation -1") rBad
  check ref "negative-dap-attach-bad-untouched" (sBad == s7)
  let (sBadBp, rBadBp) = setBreakpointsAtGeneration s7 "Main.hs" [9] (-1)
  checkEq ref "negative-dap-setbp-bad-gen"
    (RespError "bad generation -1") rBadBp
  check ref "negative-dap-setbp-bad-untouched" (sBadBp == s7)
  let (sEmpty, rEmpty) = setBreakpointsAtGeneration s7 "" [9] 7
  checkEq ref "negative-dap-setbp-empty-source"
    (RespError "missing source") rEmpty
  check ref "negative-dap-setbp-empty-untouched" (sEmpty == s7)
  let (sLine, rLine) = setBreakpointsAtGeneration s7 "Main.hs" [9, 0] 7
  checkEq ref "negative-dap-setbp-bad-line"
    (RespError "bad breakpoint line 0") rLine
  check ref "negative-dap-setbp-line-untouched" (sLine == s7)
  checkEq ref "negative-lsp-sym-empty-query"
    (Left "symbol-bad-query: workspace/symbol needs a non-empty query")
    (workspaceSymbolSearchGen ws0 e0 "" 10)
  checkEq ref "negative-lsp-sym-bad-cap"
    (Left "symbol-bad-query: workspace/symbol needs a positive limit")
    (workspaceSymbolSearchGen ws0 e0 "bar" 0)
  case workspaceApplyIncrementalEdit ws0 9 1 1 1 1 ["x = 1"] of
    Left err -> checkEq ref "negative-lsp-edit-unknown-file"
      "edit-unknown-file: unknown file" err
    Right _ -> check ref "negative-lsp-edit-unknown-file" False
  checkEq ref "negative-seq-refuses"
    (Left "bad seq -4" :: Either String Int) (validateSeq (-4))
  checkEq ref "negative-thread-zero"
    (Left "unknown thread 0" :: Either String Int) (validateThreadId 0)
  checkEq ref "negative-thread-neg"
    (Left "unknown thread -5" :: Either String Int) (validateThreadId (-5))
  checkEq ref "negative-frame-zero"
    (Left "unknown frame 0" :: Either String Int) (validateFrameId 0)
  checkEq ref "negative-frame-neg"
    (Left "unknown frame -2" :: Either String Int) (validateFrameId (-2))
  let (sNeg1, rNeg1) = dispatch s0 (ReqStackTrace (-9))
  checkEq ref "negative-dap-thread-trace"
    (RespError "unknown thread -9") rNeg1
  check ref "negative-dap-trace-untouched" (sNeg1 == s0)
  let (sNeg2, rNeg2) = dispatch s0 (ReqVariables (-3))
  checkEq ref "negative-dap-variables-ref"
    (RespError "unknown variablesReference -3") rNeg2
  check ref "negative-dap-variables-untouched" (sNeg2 == s0)
  check ref "negative-checker-rts-bump-stale"
    (isDiagCacheStale (diagCacheKey 3 rtsA casA itemsAB) 3 rtsB casA itemsAB)
  check ref "negative-checker-pkg-bump-stale"
    (isDiagCacheStale (diagCacheKey 3 rtsA casA itemsAB) 3 rtsA casB itemsAB)
  check ref "negative-checker-tampered-stale"
    (isDiagCacheStale "diag-tampered" 3 rtsA casA itemsAB)
  check ref "negative-checker-empty-stale"
    (isDiagCacheStale "" 3 rtsA casA itemsAB)
  check ref "negative-lsp-cache-bump-stale"
    (isDiagCacheStaleFor (diagCacheKeyOf 3 rtsA casA witems) 3 rtsB casA witems)
  gNeg <- newGate s0
  beforeNeg <- sessionDigest gNeg
  rNNeg1 <- runAction gNeg (GNext (-1))
  checkEq ref "negative-gate-step"
    (RespError "unknown thread -1") rNNeg1
  rNNeg2 <- runAction gNeg (GStackTrace (-2))
  checkEq ref "negative-gate-trace"
    (RespError "unknown thread -2") rNNeg2
  rNNeg3 <- runAttach gNeg (-1)
  checkEq ref "negative-gate-attach"
    (RespError "bad generation -1") rNNeg3
  rNNeg4 <- runSetBpAt gNeg "Main.hs" [9] 41
  checkEq ref "negative-gate-setbp-stale"
    (RespError (staleMsg 41 0)) rNNeg4
  afterNeg <- sessionDigest gNeg
  checkEq ref "negative-gate-digest-stable" beforeNeg afterNeg

  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
"""


def _find_ghc() -> str:
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC on PATH")


def _build_probe(tmp: Path) -> tuple[bool, str, Path | None]:
    dep = tmp / "dep"
    dep.mkdir(parents=True, exist_ok=True)
    # Sparse worktrees may not check out native-hs/codegen; the HEAD
    # blob is the identical compilation input for the probe's dep.
    shown = subprocess.run(
        ["git", "show", "HEAD:native-hs/codegen/GotInfoLayout.hs"],
        cwd=str(ROOT), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=60,
    )
    if shown.returncode != 0:
        return (False, "cannot read HEAD GotInfoLayout.hs", None)
    (dep / "GotInfoLayout.hs").write_bytes(shown.stdout)
    probe = tmp / "W199Probe.hs"
    probe.write_text(PROBE_SRC)
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir = tmp / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    exe = bindir / "w199-probe"
    ghc = _find_ghc()
    cmd = (
        [ghc, "--make", "-O1"] + STRICT_FLAGS + PACKAGES + [
            "-i" + str(GHCD),
            "-i" + str(dep),
        ]
        + (["-optl-lcrypto"] if sys.platform.startswith("linux") else [])
        + [
            "-outputdir", str(objdir),
            "-o", str(exe),
            str(probe),
        ]
    )
    proc = subprocess.run(
        cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=900,
    )
    log = proc.stdout.decode("utf-8", "replace") + proc.stderr.decode(
        "utf-8", "replace")
    if proc.returncode != 0 or not exe.exists():
        return (False, log[-4000:], None)
    return (True, log[-2000:], exe)


class UnifiedW199GhcdLspDapTriad(unittest.TestCase):
    tmp: tempfile.TemporaryDirectory[str]
    exe: Path | None = None
    build_ok: bool = False
    build_log: str = ""
    output: str = ""
    returncode: int = -1

    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w199-ghcd-lsp-dap-")
        tmp = Path(cls.tmp.name)
        ok, log, exe = _build_probe(tmp)
        cls.build_ok = ok
        cls.build_log = log
        if not ok:
            cls.exe = None
            return
        cls.exe = exe
        assert exe is not None
        proc = subprocess.run(
            [str(exe)], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=300,
        )
        cls.output = proc.stdout.decode(
            "utf-8", "replace") + proc.stderr.decode("utf-8", "replace")
        cls.returncode = proc.returncode

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _lines(self, prefix: str) -> list[str]:
        return [
            line for line in self.output.splitlines()
            if ("ok - " + prefix) in line or ("FAIL - " + prefix) in line
        ]

    def _assert_prefix_green(self, prefix: str) -> None:
        self.assertTrue(
            self.build_ok,
            "probe build failed (strict -Wall -Werror):\n"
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

    def test_regression_stale_epoch_refused(self) -> None:
        """Stale LSP/DAP generations refuse; the edit-bumped pin goes stale."""
        self._assert_prefix_green("regression-")

    def test_positive_current_generation_serves(self) -> None:
        """Current-generation LSP/DAP/cache queries serve end to end."""
        self._assert_prefix_green("positive-")

    def test_negative_malformed_refused_fail_closed(self) -> None:
        """Bad/stale/negative inputs refuse; digests unchanged."""
        self._assert_prefix_green("negative-")

    def test_source_pins_strict_foldl_and_epoch_wiring(self) -> None:
        """The audit wiring is pinned in the owned sources."""
        lsp = (GHCD / "LspServer.hs").read_text(encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", lsp)
        self.assertIn("Data.List.foldl'", lsp)
        bare = re.search(r"(?<![\w.'])foldl(?![\w'])", lsp)
        self.assertIsNone(bare, "lazy bare foldl remains in LspServer.hs")
        self.assertIn("workspaceDefinitionRangesGen", lsp)
        self.assertIn("workspaceReferencesGen", lsp)
        self.assertIn("workspaceSymbolSearchGen", lsp)
        self.assertIn("stale generation ", lsp)
        incr = (GHCD / "IncrementalChecker.hs").read_text(encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", incr)
        self.assertIn("epochFingerprint", incr)
        self.assertIn("diagCacheKey", incr)
        self.assertIn("isDiagCacheStale", incr)
        eng = (GHCD / "GhcdDapEngine.hs").read_text(encoding="utf-8")
        self.assertIn("attachAtGeneration", eng)
        self.assertIn("setBreakpointsAtGeneration", eng)
        self.assertIn("Note [DAP epoch-pinned attach and breakpoints]", eng)
        gate = (GHCD / "DapRuntimeGate.hs").read_text(encoding="utf-8")
        self.assertIn("runAttach", gate)
        self.assertIn("runSetBpAt", gate)

    def test_no_build_artifacts_under_native_hs(self) -> None:
        """The probe leaves zero .hi/.o products under native-hs/."""
        native = ROOT / "native-hs"
        strays = sorted(
            str(p) for p in list(native.rglob("*.hi")) + list(native.rglob("*.o"))
        )
        self.assertEqual([], strays, "stray build products:\n" + "\n".join(strays))


if __name__ == "__main__":
    unittest.main()

