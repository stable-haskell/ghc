#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W199-08 unified-ghcd-mcp-epoch: hardening across ghcd/MCP entrypoints.

Audit of ``native-hs/ghcd/GhcdMain.hs``, ``GhcdMcpCore.hs``,
``GhcdMcpEpoch.hs``, ``GhcdMcpTools.hs`` and ``GhcdMcpMain.hs`` (Goal 0037
Phase A, unified ``ghcd`` single binary) found one hardening gap:

* every one of the five modules accumulated resident state with lazy
  Prelude ``foldl`` (epoch eviction, decl refresh, ``Map`` unions,
  hole/call-graph traversals, seed installs). A resident daemon must
  not pile thunks behind an unbounded request stream, and any future
  strict-left-fold edit reaching for Prelude ``foldl'`` would fail to
  compile on GHC 9.8.4 (``foldl'`` is not in ``base-4.19`` Prelude).

The fix (behavior-preserving, same results on all finite inputs) converts
all thirteen accumulation sites to ``Data.List.foldl'`` behind the
GHC 9.8.4 + 9.14 compatible ``import qualified Data.List (foldl')``
idiom already used by ``GreenCst``, ``GhcdDapJson`` and
``IncrementalChecker``. The audit otherwise confirms the existing
gates: strict ``-Wall -Werror`` suite wired through both cabal files,
``maxFrameBytes``/``maxMcpFrameBytes`` framing bounds, ``maxLiveBranches``
LRU plus ``branchTtlTicks`` TTL eviction, ``maxToolTextBytes``,
``checkSliceDepth``/``checkEquivCount`` budgets, and fail-closed
INV-COMP-008 epoch mismatch (stale/unknown) plus malformed JSON-RPC
envelope refusal (``-32700``/``-32600``/``-32601``/``-32602``/``-32000``).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: pre-fix the source-audit leg fails (bare Prelude ``foldl``
  present, no compat ``Data.List (foldl')`` import); post-fix the probe
  pins the converted strict-fold accumulation semantics (LRU eviction
  drops oldest-first, decl refresh unions exactly, TTL expiry evicts
  idle branches) together with the fail-closed stale/unknown epoch,
  oversized/negative frame and malformed param refusals.
* positive (+): the base epoch resolves; a valid frame/param round-trip
  passes; speculation installs a child epoch end to end with 0 B of disk
  writes; the JSON codec round-trips; CAS fingerprints stay
  deterministic and content-sensitive. The probe itself compiles with
  only the compat ``Data.List (foldl')`` import, proving the idiom on
  the ambient GHC.
* negative (-): every malformed shape (empty/oversized texts, out-of-range
  depths/counts, bad frame sizes, impurity-gate hits, unknown epochs)
  refuses with the exact dispatcher message, the exact token render, and
  leaves live-branch count and disk writes unchanged.

The probe is compiled with ``shutil.which("ghc")`` (ambient toolchain,
9.8.4 under ``nix develop``), ``-outputdir`` inside a tempdir, and
``-optl -lcrypto`` on Linux; no ``.hi``/``.o`` may remain under
``native-hs/``.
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

OWNED_MODULES = [
    "GhcdMain.hs",
    "GhcdMcpCore.hs",
    "GhcdMcpEpoch.hs",
    "GhcdMcpTools.hs",
    "GhcdMcpMain.hs",
]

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


def _find_ghc() -> str:
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC on PATH (expected ambient ghc)")


def _build_probe() -> tuple[tempfile.TemporaryDirectory, bool, str, Path | None]:
    tmp = tempfile.TemporaryDirectory(prefix="w199-ghcd-mcp-epoch-")
    tmpdir = Path(tmp.name)
    objdir = tmpdir / "obj"
    bindir = tmpdir / "bin"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir.mkdir(parents=True, exist_ok=True)
    probe = tmpdir / "McpEpochProbe.hs"
    probe.write_text(PROBE_SRC)
    exe = bindir / "mcp-epoch-probe"
    ghc = _find_ghc()
    argv = [
        ghc, "--make", "-O1", *STRICT_FLAGS,
        "-hide-all-packages",
        "-package", "base",
        "-package", "containers",
        "-i" + str(GHCD),
        "-outputdir", str(objdir),
        "-o", str(exe),
        str(probe),
    ]
    if sys.platform.startswith("linux"):
        argv += ["-optl", "-lcrypto"]
    proc = subprocess.run(
        argv, cwd=str(ROOT), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=1200,
    )
    log = proc.stdout.decode("utf-8", "replace") + proc.stderr.decode(
        "utf-8", "replace")
    if proc.returncode != 0 or not exe.exists():
        return (tmp, False, log[-4000:], None)
    return (tmp, True, log[-2000:], exe)


PROBE_SRC = r"""module Main (main) where

import Control.Concurrent.MVar (MVar, readMVar)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.List (foldl')
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import GhcdMcpCore
  ( checkEquivCount
  , checkExpr
  , checkSliceDepth
  , checkToolText
  , fingerprintDecls
  , maxToolTextBytes
  , parseExpr
  , parseSig
  )
import GhcdMcpEpoch
  ( DeclRecord (DeclRecord)
  , EpochStore
  , EpochTokenError (..)
  , GateRejection (rejCategory, rejSpan, rejSymbol)
  , ImpurityCategory (CatFileIO)
  , TextEdit (TextEdit)
  , WorkspaceEpoch (epFiles, epId)
  , WorkspaceFile (wfLines)
  , advanceClock
  , baseEpoch
  , branchTtlTicks
  , checkEditPure
  , checkFrameBytes
  , commitOverlay
  , lookupEpoch
  , maxLiveBranches
  , maxMcpFrameBytes
  , newStore
  , renderEpochTokenError
  , speculatePatch
  , storeDiskWrites
  , storeLiveBranches
  , validateEpochToken
  )
import GhcdMcpJson
  ( jArr
  , jBool
  , jNull
  , jNum
  , jObj
  , jStr
  , parseJson
  , renderJson
  )
import GhcdMcpTypes (NameSpaceTag (NsValue), Span (Span), symIdOf)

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

fixturePath :: FilePath
fixturePath = "F"

fixtureLines :: [String]
fixtureLines =
  [ "module Main"
  , "sig inc :: Int -> Int"
  , "def inc x = (+ x 1)"
  ]

mkDecl :: String -> String -> String -> DeclRecord
mkDecl name sig body = DeclRecord
  (symIdOf "main" "Main" name NsValue)
  name
  sig
  body
  fixturePath
  (Span fixturePath 2 1 2 (length body + 1))
  ["x"]
  1
  2

newFixtureStore :: IO (MVar EpochStore)
newFixtureStore = do
  store <- newStore
  let decls =
        [ mkDecl "inc" "Int -> Int" "(+ x 1)"
        , mkDecl "double" "Int -> Int" "(* x 2)"
        ]
      pairs = [(dSym, d) | d@(DeclRecord dSym _ _ _ _ _ _ _ _) <- decls]
  _ <- baseEpoch store [(fixturePath, fixtureLines)] pairs
  pure store

editsFor :: Int -> [TextEdit]
editsFor i = [TextEdit fixturePath 1 1 ["rev " ++ show i]]

reparseEmpty :: WorkspaceFile -> Map.Map a DeclRecord -> [(b, DeclRecord)]
reparseEmpty _wf _old = []

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  store <- newFixtureStore

  -- Regression: strict-fold accumulation semantics plus fail-closed
  -- epoch/frame/param refusals (INV-COMP-008).
  eids <- mapM
    (\i -> speculatePatch store 0 (editsFor i) checkEditPure reparseEmpty)
    ([1 .. 40] :: [Int])
  case sequence eids of
    Left err -> do
      hPutStrLn stderr ("  setup flood: " ++ show err)
      check ref "regression-setup-flood" False
    Right bids -> case bids of
      [] -> check ref "regression-setup-flood" False
      (b1 : _) -> do
        check ref "regression-setup-flood" True
        live <- storeLiveBranches store
        checkEq ref "regression-evict-live-cap" (1 + maxLiveBranches) live
        mOld <- lookupEpoch store b1
        checkEq ref "regression-evict-oldest-gone" Nothing mOld
        case reverse bids of
          [] -> check ref "regression-evict-newest-present" False
          (bN : _) -> do
            mNew <- lookupEpoch store bN
            case mNew of
              Nothing -> check ref "regression-evict-newest-present" False
              Just epN -> do
                check ref "regression-evict-newest-present" True
                checkEq ref "regression-evict-newest-id" bN (epId epN)
        st <- readMVar store
        checkEq ref "regression-stale-token"
          (Left (EpochTokenStale b1)) (validateEpochToken st b1)
        checkEq ref "regression-stale-render"
          ("stale epoch " ++ show b1)
          (renderEpochTokenError (EpochTokenStale b1))
  checkEq ref "regression-unknown-render"
    "unknown epoch 99999"
    (renderEpochTokenError (EpochTokenUnknown 99999))
  checkEq ref "regression-bad-render"
    "bad epoch token: nope"
    (renderEpochTokenError (EpochTokenBad "nope"))
  st0 <- readMVar store
  checkEq ref "regression-unknown-token"
    (Left (EpochTokenUnknown 99999)) (validateEpochToken st0 99999)
  mGone <- lookupEpoch store 99999
  checkEq ref "regression-unknown-absent" Nothing mGone
  checkEq ref "regression-frame-oversized"
    (Left (EpochTokenBad ("oversized frame " ++ show (maxMcpFrameBytes + 1)
      ++ " bytes (limit " ++ show maxMcpFrameBytes ++ ")")))
    (checkFrameBytes (maxMcpFrameBytes + 1))
  checkEq ref "regression-frame-negative"
    (Left (EpochTokenBad "negative frame size -5"))
    (checkFrameBytes (-5))
  checkEq ref "regression-tool-empty"
    (Left "symbol: missing or empty parameter") (checkToolText "symbol" "")
  checkEq ref "regression-depth-neg"
    (Left "bad depth -1: depth must be 0..32") (checkSliceDepth (-1))
  checkEq ref "regression-count-zero"
    (Left "bad num_tests 0: num_tests must be 1..100000")
    (checkEquivCount 0)

  -- TTL expiry evicts idle branches (strict delete-fold order).
  store2 <- newFixtureStore
  r1 <- speculatePatch store2 0 (editsFor 1) checkEditPure reparseEmpty
  case r1 of
    Left err -> do
      hPutStrLn stderr ("  setup ttl branch: " ++ show err)
      check ref "regression-setup-ttl" False
    Right tb1 -> do
      check ref "regression-setup-ttl" True
      advanceClock store2 (branchTtlTicks + 10)
      r2 <- speculatePatch store2 0 (editsFor 2) checkEditPure reparseEmpty
      case r2 of
        Left err -> do
          hPutStrLn stderr ("  setup ttl refresh: " ++ show err)
          check ref "regression-ttl-refreshed" False
        Right _tb2 -> do
          check ref "regression-ttl-refreshed" True
          mIdle <- lookupEpoch store2 tb1
          checkEq ref "regression-ttl-evicted" Nothing mIdle
          st2 <- readMVar store2
          checkEq ref "regression-ttl-stale"
            (Left (EpochTokenStale tb1)) (validateEpochToken st2 tb1)

  -- Positive (+): valid epoch/frame/param/codec round-trips pass.
  checkEq ref "positive-strict-fold-left"
    (55 :: Int) (Data.List.foldl' (+) 0 ([1 .. 10] :: [Int]))
  checkEq ref "positive-frame-empty" (Right ()) (checkFrameBytes 0)
  checkEq ref "positive-frame-limit"
    (Right ()) (checkFrameBytes maxMcpFrameBytes)
  checkEq ref "positive-tool-text"
    (Right "inc") (checkToolText "symbol" "inc")
  checkEq ref "positive-depth" (Right 4) (checkSliceDepth 4)
  checkEq ref "positive-count" (Right 64) (checkEquivCount 64)
  case validateEpochToken st0 0 of
    Left err -> do
      hPutStrLn stderr ("  epoch 0: " ++ show err)
      check ref "positive-epoch0-resolves" False
    Right ep0 -> checkEq ref "positive-epoch0-resolves" 0 (epId ep0)
  let fp1 = fingerprintDecls [("inc", "Int -> Int", "(+ x 1)", [])] Map.empty
      fp2 = fingerprintDecls [("inc", "Int -> Int", "(+ x 1)", [])] Map.empty
      fp3 = fingerprintDecls [("inc", "Int -> Int", "(+ x 2)", [])] Map.empty
  checkEq ref "positive-cas-deterministic" fp1 fp2
  check ref "positive-cas-distinguishes" (fp1 /= fp3)
  case parseExpr "(+ x 1)" of
    Left e -> do
      hPutStrLn stderr ("  parse: " ++ e)
      check ref "positive-check-passes" False
    Right body ->
      case checkExpr
             (Map.fromList [("x", parseSig "Int")]) body (parseSig "Int") of
        Right () -> check ref "positive-check-passes" True
        Left _te -> check ref "positive-check-passes" False
  let payload = jObj
        [ ("jsonrpc", jStr "2.0")
        , ("id", jNum 1)
        , ("result", jObj [("epoch", jNum 0), ("live", jBool True)])
        , ("tags", jArr [jStr "a", jNull])
        ]
  case parseJson (renderJson payload) of
    Right v -> checkEq ref "positive-json-roundtrip" payload v
    Left e -> do
      hPutStrLn stderr ("  json: " ++ e)
      check ref "positive-json-roundtrip" False
  store3 <- newFixtureStore
  r3 <- speculatePatch store3 0
    [TextEdit fixturePath 2 2 ["sig inc :: Int -> Int -> Int"]]
    checkEditPure reparseEmpty
  case r3 of
    Left err -> do
      hPutStrLn stderr ("  speculate: " ++ show err)
      check ref "positive-spec-setup" False
    Right eid -> do
      check ref "positive-spec-setup" True
      mep <- lookupEpoch store3 eid
      case mep of
        Nothing -> check ref "positive-spec-visible" False
        Just ep -> do
          checkEq ref "positive-spec-epoch" eid (epId ep)
          case Map.lookup fixturePath (epFiles ep) of
            Nothing -> check ref "positive-spec-lines" False
            Just wf -> checkEq ref "positive-spec-lines"
              ["module Main", "sig inc :: Int -> Int -> Int"
              , "def inc x = (+ x 1)"]
              (wfLines wf)
      committed <- commitOverlay store3 eid
      check ref "positive-commit" committed
      refused <- commitOverlay store3 99999
      check ref "positive-commit-unknown-refused" (not refused)
  w <- storeDiskWrites store3
  checkEq ref "positive-disk-zero" 0 w
  checkEq ref "positive-gate-pure"
    (Right ()) (checkEditPure "module Main" 1)

  -- Negative (-): every malformed shape refuses exactly and the store
  -- is unchanged by the whole refusal battery.
  liveNeg0 <- storeLiveBranches store3
  checkEq ref "negative-text-empty"
    (Left "decl: missing or empty parameter") (checkToolText "decl" "")
  let big = replicate (maxToolTextBytes + 1) 'x'
  checkEq ref "negative-text-oversized"
    (Left ("f: oversized parameter (" ++ show (maxToolTextBytes + 1)
      ++ " chars, limit " ++ show maxToolTextBytes ++ ")"))
    (checkToolText "f" big)
  checkEq ref "negative-depth-huge"
    (Left "bad depth 33: depth must be 0..32") (checkSliceDepth 33)
  checkEq ref "negative-count-huge"
    (Left "bad num_tests 100001: num_tests must be 1..100000")
    (checkEquivCount 100001)
  checkEq ref "negative-frame-limit-plus-one"
    (Left (EpochTokenBad ("oversized frame " ++ show (maxMcpFrameBytes + 1)
      ++ " bytes (limit " ++ show maxMcpFrameBytes ++ ")")))
    (checkFrameBytes (maxMcpFrameBytes + 1))
  case checkEditPure "now call readFile please" 7 of
    Left rej -> do
      checkEq ref "negative-gate-category" CatFileIO (rejCategory rej)
      checkEq ref "negative-gate-symbol" "readFile" (rejSymbol rej)
      checkEq ref "negative-gate-span"
        (Span "<edit>" 7 10 7 18) (rejSpan rej)
    Right () -> check ref "negative-gate-refuses" False
  mGone2 <- lookupEpoch store3 99999
  checkEq ref "negative-unknown-absent" Nothing mGone2
  liveNeg1 <- storeLiveBranches store3
  checkEq ref "negative-store-unchanged" liveNeg0 liveNeg1
  w2 <- storeDiskWrites store3
  checkEq ref "negative-disk-zero" 0 w2

  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
"""


def _read_module(name: str) -> str:
    return (GHCD / name).read_text(encoding="utf-8")


def _code_text(name: str) -> str:
    """Module text without full-line ``--`` comments (audit leg)."""
    kept = []
    for line in _read_module(name).splitlines():
        if line.lstrip().startswith("--"):
            continue
        kept.append(line)
    return "\n".join(kept)


class McpEpochTriad(unittest.TestCase):
    exe: Path | None = None
    tmp: tempfile.TemporaryDirectory | None = None
    build_ok: bool = False
    build_log: str = ""
    output: str = ""
    returncode: int = -1

    @classmethod
    def setUpClass(cls) -> None:
        tmp, ok, log, exe = _build_probe()
        cls.tmp = tmp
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

    # Triad legs (behavioral, via the strict-flags probe).

    def test_regression_strict_fold_epoch_refusals(self) -> None:
        """LRU/TTL eviction order plus fail-closed epoch/frame/param refusals."""
        self._assert_prefix_green("regression-")

    def test_positive_valid_epoch_frame_param_roundtrips(self) -> None:
        """Valid epoch/frame/param/codec/speculate paths pass end to end."""
        self._assert_prefix_green("positive-")

    def test_negative_malformed_shapes_refused_fail_closed(self) -> None:
        """Malformed shapes refuse exactly; store and disk unchanged."""
        self._assert_prefix_green("negative-")

    # Audit legs (structural; run even if the probe build fails).

    def test_audit_strict_flags_wired_in_cabal(self) -> None:
        for cabal in ("ghcd.cabal", "ghcd-mcp.cabal"):
            text = (GHCD / cabal).read_text(encoding="utf-8")
            for flag in STRICT_FLAGS:
                self.assertIn(flag, text, cabal + " misses " + flag)

    def test_audit_compat_strict_fold_in_all_modules(self) -> None:
        for name in OWNED_MODULES:
            code = _code_text(name)
            self.assertIn(
                "import qualified Data.List (foldl')", code,
                name + " misses the GHC 9.8.4 + 9.14 compat strict-fold import",
            )
            scrubbed = code.replace("foldl'", "@@STRICT@@")
            self.assertIsNone(
                re.search(r"(?<![A-Za-z0-9_'])foldl(?![A-Za-z0-9_'])", scrubbed),
                name + " still uses lazy Prelude foldl",
            )

    def test_audit_bounded_framing_and_budgets(self) -> None:
        main = _read_module("GhcdMain.hs")
        self.assertIn("maxFrameBytes = 64 * 1024 * 1024", main)
        self.assertGreaterEqual(
            main.count("n <= fromIntegral maxFrameBytes"), 2,
            "LSP and DAP loops must both enforce maxFrameBytes",
        )
        epoch = _read_module("GhcdMcpEpoch.hs")
        self.assertIn("maxMcpFrameBytes = 64 * 1024 * 1024", epoch)
        self.assertIn("checkFrameBytes", epoch)
        self.assertIn("maxLiveBranches", epoch)
        self.assertIn("branchTtlTicks", epoch)
        core = _read_module("GhcdMcpCore.hs")
        self.assertIn("maxToolTextBytes = 1024 * 1024", core)
        self.assertIn("checkToolText", core)
        self.assertIn("checkSliceDepth", core)
        self.assertIn("checkEquivCount", core)
        self.assertIn("depth must be 0..32", core)
        self.assertIn("num_tests must be 1..100000", core)
        tools = _read_module("GhcdMcpTools.hs")
        for gate in (
            "checkFrameText",
            "validateSliceArgs",
            "validateFillArgs",
            "validateEquivArgs",
            "validateSpeculateArgs",
        ):
            self.assertIn(gate, tools)
        self.assertIn("too many edits (limit 1024)", tools)

    def test_audit_fail_closed_entrypoints(self) -> None:
        main = _read_module("GhcdMain.hs")
        for snippet in (
            '"parse error"',
            "-32700",
            "bad jsonrpc version",
            "params must be an object",
            "missing method",
            "bad id",
            "-32600",
            "unknown tool: ",
            "tools/call needs name and arguments",
            "method not found: ",
            "-32601",
            "-32602",
            "epoch must be a non-negative integer",
            "unknown file: ",
            "-32000",
        ):
            self.assertIn(snippet, main, "GhcdMain.hs misses " + snippet)
        mcp = _read_module("GhcdMcpMain.hs")
        for snippet in (
            "cannot read input",
            "usage: ghcd-mcp",
            "seedsOf",
            "LineBuffering",
        ):
            self.assertIn(snippet, mcp, "GhcdMcpMain.hs misses " + snippet)

    def test_no_build_artifacts_under_native_hs(self) -> None:
        leftovers = sorted(
            str(p) for p in (ROOT / "native-hs").rglob("*")
            if p.suffix in (".hi", ".o") and p.is_file()
        )
        self.assertEqual([], leftovers, "stray build artifacts:\n" + "\n".join(leftovers))


if __name__ == "__main__":
    unittest.main()

