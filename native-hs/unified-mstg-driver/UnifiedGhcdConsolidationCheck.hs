-- SPDX-License-Identifier: Apache-2.0
-- | WO-Q2 acceptance for the unified @ghcd@ multi-protocol
-- consolidation (@INV-QUAL-001@, @INV-QUAL-004@, @INV-QUAL-007@).
--
-- The @INV-QUAL-007@ test triad lives entirely in this file:
--
-- * Regression leg: flags the old driver rejected as unknown
--   (@-dynamic-too@, @-dynload@, @--emit-legacy-hi@, @--lsp@,
--   @--dap@, @--mcp@) are now accepted cleanly by 'parseCliFlags'
--   (regression repro: each used to fail with @unknown flag@).
-- * Positive (@+@) leg: end-to-end in-process dispatch smoke tests
--   through 'dispatchProtocolMode' for @--lsp@, @--dap@, @--mcp@,
--   @--emit-legacy-hi@, @--pkg-cas@, and @--native-cpp@, each
--   succeeding with real module responses (valid capabilities,
--   threads, status, projection, pack verification, expansion).
--   Boundary inputs (@--pkg-cas=@ spellings, combined
--   @-dynamic-too --lsp@) are covered as valid positive cases.
-- * Negative (@-@) leg: unknown flags, conflicting protocol modes
--   (@--lsp --dap@), a missing or empty @--pkg-cas@ path, a missing
--   on-disk pack, and malformed JSON-RPC frames all fail closed
--   deterministically (rejected parses, nonzero exits, @-32700@
--   envelopes; zero crashes, zero silent acceptance).
--
-- Build (from the worktree root, explicit per-directory @-i@
-- entries; never @-inative-hs/*@):
--
-- @
-- PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- $PINNED_GHC --make -O1 -Wall -Werror \
--   -package base -package bytestring -package containers \
--   -package directory -package filepath -package process \
--   -package unix -package time -package ghc -package ghc-boot \
--   -inative-hs/unified-mstg-driver \
--   -inative-hs/cli-help \
--   -inative-hs/mstg-backend-bridge \
--   -inative-hs/artifact-abi \
--   -inative-hs/ghcd-lsp \
--   -inative-hs/ghcd-cst \
--   -inative-hs/ghcd-dap \
--   -inative-hs/got-info-table \
--   -inative-hs/ghcd-mcp \
--   -inative-hs/decl-scc-frontend \
--   -inative-hs/legacy-hi-projector \
--   -inative-hs/pkg-cas \
--   -inative-hs/hs-cpp \
--   native-hs/unified-mstg-driver/UnifiedGhcdConsolidationCheck.hs \
--   -o /tmp/ghcd-consolidation-check
-- @
--
-- Run @\/tmp\/ghcd-consolidation-check@: exits 0 with @failures: 0@.
module Main (main) where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import UnifiedCliFlags
  ( CliFlags (..)
  , StopPhase (..)
  , defaultCliFlags
  , parseCliFlags
  )
import UnifiedGhcdDaemon
  ( dapSmokeOk
  , dispatchProtocolMode
  , legacyHiSmoke
  , lspSmokeResponses
  , mcpMalformedSmoke
  , mcpStatusSmoke
  , nativeCppSmoke
  , pkgCasSmokePack
  )

-- ---------------------------------------------------------------------------
-- Counters
-- ---------------------------------------------------------------------------

data Ctx = Ctx
  { ctxAssertions :: !(IORef Int)
  , ctxFailures :: !(IORef Int)
  , ctxNotes :: !(IORef [String])
  }

newCtx :: IO Ctx
newCtx = do
  a <- newIORef 0
  f <- newIORef 0
  n <- newIORef []
  return (Ctx a f n)

check :: Ctx -> Bool -> String -> IO ()
check ctx ok note = do
  atomicModifyIORef' (ctxAssertions ctx) (\n -> (n + 1, ()))
  case ok of
    True -> return ()
    False -> do
      atomicModifyIORef' (ctxFailures ctx) (\n -> (n + 1, ()))
      atomicModifyIORef' (ctxNotes ctx) (\ns -> (note : ns, ()))

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | Dispatch parsed flags and require exit code 0.
expectDispatchOk :: Ctx -> String -> [String] -> IO ()
expectDispatchOk ctx label argv = case parseCliFlags argv of
  Left err -> check ctx False (label ++ ": parse failed: " ++ err)
  Right flags -> do
    out <- dispatchProtocolMode flags
    case out of
      Just (0, _) -> check ctx True label
      Just (code, body) ->
        check ctx False (label ++ ": exit " ++ show code ++ ": " ++ body)
      Nothing -> check ctx False (label ++ ": no dispatch for mode flags")

-- | Dispatch parsed flags and require the exact exit code plus a body
-- fragment.
expectDispatchBody :: Ctx -> String -> [String] -> Int -> String -> IO ()
expectDispatchBody ctx label argv wantCode wantFrag = case parseCliFlags argv of
  Left err -> check ctx False (label ++ ": parse failed: " ++ err)
  Right flags -> do
    out <- dispatchProtocolMode flags
    case out of
      Just (code, body) ->
        check ctx (code == wantCode && wantFrag `isInfixOf` body)
          (label ++ ": exit " ++ show code ++ ": " ++ body)
      Nothing -> check ctx False (label ++ ": no dispatch for mode flags")

-- ---------------------------------------------------------------------------
-- Regression leg: previously rejected flags now parse cleanly
-- ---------------------------------------------------------------------------

regressionLeg :: Ctx -> IO ()
regressionLeg ctx = do
  case parseCliFlags ["-dynamic-too", "-c"] of
    Left err -> check ctx False ("regression: -dynamic-too rejected: " ++ err)
    Right flags -> check ctx (flagDynamicTooSeen flags && flagStop flags == Just StopCompile)
      "regression: -dynamic-too accepted as single-pass PIC no-op"
  case parseCliFlags ["-dynload"] of
    Left err -> check ctx False ("regression: -dynload rejected: " ++ err)
    Right flags -> check ctx (flagDynamicTooSeen flags)
      "regression: -dynload accepted as single-pass PIC no-op"
  case parseCliFlags ["-c"] of
    Left err -> check ctx False ("regression: baseline -c rejected: " ++ err)
    Right flags -> check ctx (not (flagDynamicTooSeen flags))
      "regression: no dynamic-too means flagDynamicTooSeen stays False"
  case parseCliFlags ["--emit-legacy-hi"] of
    Left err -> check ctx False ("regression: --emit-legacy-hi rejected: " ++ err)
    Right flags -> check ctx (flagEmitLegacyHi flags)
      "regression: --emit-legacy-hi accepted"
  case parseCliFlags ["--lsp"] of
    Left err -> check ctx False ("regression: --lsp rejected: " ++ err)
    Right flags -> check ctx (flagLsp flags)
      "regression: --lsp accepted"
  case parseCliFlags ["--dap"] of
    Left err -> check ctx False ("regression: --dap rejected: " ++ err)
    Right flags -> check ctx (flagDap flags)
      "regression: --dap accepted"
  case parseCliFlags ["--mcp"] of
    Left err -> check ctx False ("regression: --mcp rejected: " ++ err)
    Right flags -> check ctx (flagMcp flags)
      "regression: --mcp accepted"
  case parseCliFlags ["--pkg-cas", "/tmp/x.pkgcas"] of
    Left err -> check ctx False ("regression: --pkg-cas rejected: " ++ err)
    Right flags -> check ctx (flagPkgCas flags == Just "/tmp/x.pkgcas")
      "regression: --pkg-cas accepted with path"
  case parseCliFlags ["--pkg-cas=/tmp/y.pkgcas"] of
    Left err -> check ctx False ("regression: --pkg-cas= rejected: " ++ err)
    Right flags -> check ctx (flagPkgCas flags == Just "/tmp/y.pkgcas")
      "regression: --pkg-cas= accepted with path"
  case parseCliFlags ["--native-cpp"] of
    Left err -> check ctx False ("regression: --native-cpp rejected: " ++ err)
    Right flags -> check ctx (flagNativeCpp flags)
      "regression: --native-cpp accepted"
  case parseCliFlags ["-dynamic-too", "--lsp"] of
    Left err -> check ctx False ("regression: combined -dynamic-too --lsp rejected: " ++ err)
    Right flags -> check ctx (flagDynamicTooSeen flags && flagLsp flags)
      "regression: -dynamic-too combines cleanly with --lsp"

-- ---------------------------------------------------------------------------
-- Positive (+) leg: valid in-process dispatch through the daemon
-- ---------------------------------------------------------------------------

positiveLeg :: Ctx -> FilePath -> IO ()
positiveLeg ctx tmpDir = do
  check ctx (not (null lspSmokeResponses) && any ("capabilities" `isInfixOf`) lspSmokeResponses)
    "positive: --lsp answers initialize with valid capabilities"
  check ctx dapSmokeOk
    "positive: --dap answers threads on a valid empty session"
  mcpResp <- mcpStatusSmoke
  case mcpResp of
    Just body -> check ctx ("tools" `isInfixOf` body)
      "positive: --mcp answers ghcd.status with a valid tool list"
    Nothing -> check ctx False "positive: --mcp produced no response"
  check ctx legacyHiSmoke
    "positive: --emit-legacy-hi projects and round-trips a valid record"
  packOk <- pkgCasSmokePack (tmpDir </> "smoke.pkgcas")
  check ctx packOk
    "positive: --pkg-cas builds and verifies a valid pack"
  cppOk <- nativeCppSmoke
  check ctx cppOk
    "positive: --native-cpp expands and unlits valid sources"
  expectDispatchOk ctx "positive: dispatch --lsp succeeds" ["--lsp"]
  expectDispatchOk ctx "positive: dispatch --dap succeeds" ["--dap"]
  expectDispatchBody ctx "positive: dispatch --mcp succeeds" ["--mcp"] 0 "tools"
  expectDispatchOk ctx "positive: dispatch --emit-legacy-hi succeeds" ["--emit-legacy-hi"]
  expectDispatchOk ctx "positive: dispatch --native-cpp succeeds" ["--native-cpp"]
  expectDispatchBody ctx "positive: dispatch --pkg-cas succeeds"
    ["--pkg-cas", tmpDir </> "smoke.pkgcas"] 0 "pkg-cas ok"
  out <- dispatchProtocolMode defaultCliFlags
  case out of
    Just _ -> check ctx False "positive: no-mode dispatch must stay Nothing"
    Nothing -> check ctx True "positive: no-mode dispatch stays Nothing"

-- ---------------------------------------------------------------------------
-- Negative (-) leg: malformed input fails closed deterministically
-- ---------------------------------------------------------------------------

negativeLeg :: Ctx -> IO ()
negativeLeg ctx = do
  case parseCliFlags ["--bogus-xyz"] of
    Left _ -> check ctx True "negative: unknown flag refused"
    Right _ -> check ctx False "negative: unknown flag silently accepted"
  case parseCliFlags ["--lsp", "--dap"] of
    Left _ -> check ctx True "negative: conflicting --lsp --dap refused"
    Right _ -> check ctx False "negative: conflicting --lsp --dap accepted"
  case parseCliFlags ["--mcp", "--dap"] of
    Left _ -> check ctx True "negative: conflicting --mcp --dap refused"
    Right _ -> check ctx False "negative: conflicting --mcp --dap accepted"
  case parseCliFlags ["--pkg-cas"] of
    Left _ -> check ctx True "negative: missing --pkg-cas path refused"
    Right _ -> check ctx False "negative: missing --pkg-cas path accepted"
  case parseCliFlags ["--pkg-cas="] of
    Left _ -> check ctx True "negative: empty --pkg-cas= path refused"
    Right _ -> check ctx False "negative: empty --pkg-cas= path accepted"
  malformed <- mcpMalformedSmoke
  case malformed of
    Just body -> check ctx ("32700" `isInfixOf` body)
      "negative: malformed JSON-RPC frame fails closed with -32700"
    Nothing -> check ctx False "negative: malformed frame produced silence"
  expectDispatchBody ctx "negative: dispatch --pkg-cas on a missing pack fails"
    ["--pkg-cas", "/nonexistent-dir-zz9/missing.pkgcas"] 1 "pkg-cas"
  conflictOut <- dispatchProtocolMode (defaultCliFlags {flagLsp = True, flagDap = True})
  case conflictOut of
    Just (code, _) -> check ctx (code /= 0)
      "negative: dispatch refuses conflicting protocol modes"
    Nothing -> check ctx False "negative: dispatch ignored conflicting modes"

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  ctx <- newCtx
  tmpBase <- getTemporaryDirectory
  let tmpDir = tmpBase </> "ghcd-q2-consolidation"
  createDirectoryIfMissing True tmpDir
  regressionLeg ctx
  positiveLeg ctx tmpDir
  negativeLeg ctx
  assertions <- readIORef (ctxAssertions ctx)
  failures <- readIORef (ctxFailures ctx)
  notes <- readIORef (ctxNotes ctx)
  putStrLn ("assertions: " ++ show assertions)
  putStrLn ("failures: " ++ show failures)
  putStrLn "skips: 0"
  case failures of
    0 -> exitSuccess
    _ -> do
      mapM_ (hPutStrLn stderr) notes
      exitFailure
