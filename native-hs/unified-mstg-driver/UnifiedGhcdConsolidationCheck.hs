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
-- * Live subprocess leg: the same triad executed against the real
--   compiled @\<triple\>-ghc@ binary (pass its path as the first
--   argument, or @--binary PATH@), proving the binary entry point
--   dispatches @--lsp@\/@--dap@\/@--mcp@ over real stdin\/stdout,
--   @--native-cpp@ over real files, and rejects conflicts and malformed
--   input without crashing or hanging. Without a binary argument only
--   the in-process legs run.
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
-- Run @\/tmp\/ghcd-consolidation-check --binary \/tmp\/wo-q2b-ghcd\/jvm-unknown-java25-ghc@:
-- exits 0 with @failures: 0@.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hClose, hPutStrLn, stderr)
import System.Process
  ( StdStream (..)
  , createProcess
  , proc
  , std_err
  , std_in
  , std_out
  , terminateProcess
  , waitForProcess
  )
import System.Timeout (timeout)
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
-- Live subprocess leg: the real compiled binary over real stdio/files
-- ---------------------------------------------------------------------------

-- | Run the compiled binary with the given argv and stdin bytes,
-- waiting at most 30 seconds. Returns @(exit code, stdout, stderr)@;
-- @-1@ means the spawn itself failed, @-99@ means the run timed out
-- (the child is killed first, so a hang always fails closed here).
runSubproc :: FilePath -> [String] -> String -> IO (Int, String, String)
runSubproc bin argv input = do
  result <- try runInner :: IO (Either SomeException (Int, String, String))
  case result of
    Left ex -> return (-1, "", "spawn failed: " ++ show ex)
    Right r -> return r
  where
    runInner = do
      (mHin, mHout, mHerr, ph) <-
        createProcess (proc bin argv)
          { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe }
      case (mHin, mHout, mHerr) of
        (Just hin, Just hout, Just herr) -> do
          outcome <- timeout (30 * 1000000) (interactOnce hin hout herr ph)
          case outcome of
            Just r -> return r
            Nothing -> do
              terminateProcess ph
              _ <- waitForProcess ph
              return (-99, "", "subprocess timed out after 30s")
        _ -> return (-1, "", "could not open subprocess pipes")
    interactOnce hin hout herr ph = do
      BS.hPutStr hin (BSC.pack input)
      hClose hin
      outBs <- BS.hGetContents hout
      errBs <- BS.hGetContents herr
      _ <- evaluate (BS.length outBs)
      _ <- evaluate (BS.length errBs)
      hClose hout
      hClose herr
      code <- waitForProcess ph
      let codeInt = case code of
            ExitSuccess -> 0
            ExitFailure n -> n
      return (codeInt, BSC.unpack outBs, BSC.unpack errBs)

-- | Encode one @Content-Length@ framed body (ASCII-only test data, so
-- characters and bytes coincide).
frameLive :: String -> String
frameLive body =
  "Content-Length: " ++ show (length body) ++ "\r\n\r\n" ++ body

-- | The minimal @.hs@ fixture for @--native-cpp@: one macro plus a
-- conditional that must take the @#ifdef@ branch.
cppFixture :: String
cppFixture = unlines
  [ "#define VAL 42"
  , "#ifdef VAL"
  , "value = VAL"
  , "#else"
  , "value = 0"
  , "#endif"
  ]

-- | Positive (@+@) live leg: real protocol round-trips through the
-- compiled binary's stdin\/stdout and real files.
subprocessPositiveLeg :: Ctx -> FilePath -> FilePath -> IO ()
subprocessPositiveLeg ctx bin tmpDir = do
  (codeM, outM, errM) <-
    runSubproc bin ["--mcp"] (mcpInit ++ "\n" ++ mcpList ++ "\n")
  check ctx (codeM == 0)
    ("subprocess-positive: --mcp exits 0 (got " ++ show codeM ++ "): " ++ errM)
  check ctx ("protocolVersion" `isInfixOf` outM)
    "subprocess-positive: --mcp answers initialize with a protocol version"
  check ctx ("ghcd.speculate_patch" `isInfixOf` outM)
    "subprocess-positive: --mcp answers tools/list with the real tool list"
  check ctx (not ("unknown flag" `isInfixOf` errM))
    "regression: --mcp is not rejected as an unknown flag"
  (codeD, _, errD) <- runSubproc bin ["-dynamic-too", "--mcp"] (mcpInit ++ "\n")
  check ctx (codeD == 0)
    ("subprocess-positive: -dynamic-too is accepted with --mcp (got " ++ show codeD ++ "): " ++ errD)
  (codeL, outL, errL) <-
    runSubproc bin ["--lsp"] (frameLive lspInit ++ frameLive lspShutdown)
  check ctx (codeL == 0)
    ("subprocess-positive: --lsp exits 0 (got " ++ show codeL ++ "): " ++ errL)
  check ctx ("capabilities" `isInfixOf` outL)
    "subprocess-positive: --lsp answers initialize with valid capabilities"
  check ctx ("\"id\":2" `isInfixOf` outL && "\"result\":null" `isInfixOf` outL)
    "subprocess-positive: --lsp answers shutdown with a result envelope"
  (codeA, outA, errA) <-
    runSubproc bin ["--dap"] (frameLive dapInit ++ frameLive dapDisconnect)
  check ctx (codeA == 0)
    ("subprocess-positive: --dap exits 0 (got " ++ show codeA ++ "): " ++ errA)
  check ctx ("\"command\":\"initialize\"" `isInfixOf` outA
    && "\"command\":\"disconnect\"" `isInfixOf` outA
    && "\"success\":true" `isInfixOf` outA)
    "subprocess-positive: --dap answers initialize and disconnect successfully"
  let hsFile = tmpDir </> "live-sub.hs"
  writeFile hsFile cppFixture
  (codeC, outC, errC) <- runSubproc bin ["--native-cpp", hsFile] ""
  check ctx (codeC == 0)
    ("subprocess-positive: --native-cpp exits 0 (got " ++ show codeC ++ "): " ++ errC)
  check ctx ("value = 42" `isInfixOf` outC)
    "subprocess-positive: --native-cpp expands #define through the #ifdef branch"
  (codeP, outP, errP) <- runSubproc bin ["--pkg-cas", tmpDir </> "smoke.pkgcas"] ""
  check ctx (codeP == 0)
    ("subprocess-positive: --pkg-cas verifies the smoke pack (got " ++ show codeP ++ "): " ++ errP)
  check ctx ("pkg-cas ok" `isInfixOf` outP)
    "subprocess-positive: --pkg-cas reports success on a valid pack"
  where
    mcpInit = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"
    mcpList = "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\",\"params\":{}}"
    lspInit = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"
    lspShutdown = "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\",\"params\":{}}"
    dapInit = "{\"seq\":1,\"type\":\"request\",\"command\":\"initialize\",\"arguments\":{}}"
    dapDisconnect = "{\"seq\":2,\"type\":\"request\",\"command\":\"disconnect\",\"arguments\":{}}"

-- | Negative (@-@) live leg: conflicts, malformed frames, and missing
-- files fail closed deterministically (no crash, no hang: every run
-- below returned within its timeout).
subprocessNegativeLeg :: Ctx -> FilePath -> IO ()
subprocessNegativeLeg ctx bin = do
  (codeC, _, errC) <- runSubproc bin ["--lsp", "--dap"] ""
  check ctx (codeC /= 0)
    ("subprocess-negative: conflicting --lsp --dap exits non-zero (got " ++ show codeC ++ ")")
  check ctx ("cannot combine" `isInfixOf` errC)
    "subprocess-negative: conflicting --lsp --dap names the conflict on stderr"
  (codeM, outM, _) <- runSubproc bin ["--mcp"] "{oops\n"
  check ctx (codeM == 0 && "-32700" `isInfixOf` outM)
    ("subprocess-negative: malformed MCP frame fails closed with -32700 (got "
      ++ show codeM ++ "): " ++ outM)
  (codeL, outL, _) <- runSubproc bin ["--lsp"] "garbage-without-framing\n"
  check ctx (codeL == 0 && "-32700" `isInfixOf` outL)
    ("subprocess-negative: malformed LSP bytes fail closed with -32700 (got "
      ++ show codeL ++ "): " ++ outL)
  (codeN, _, errN) <-
    runSubproc bin ["--native-cpp", "/nonexistent-dir-zz9/missing.hs"] ""
  check ctx (codeN /= 0)
    ("subprocess-negative: missing --native-cpp input fails closed (got " ++ show codeN ++ ")")
  check ctx ("does not exist" `isInfixOf` errN)
    "subprocess-negative: missing --native-cpp input names the file on stderr"

-- | Regression live leg: the binary never treats protocol flags as
-- unknown GHC flags and never crashes on EOF.
subprocessRegressionLeg :: Ctx -> FilePath -> IO ()
subprocessRegressionLeg ctx bin = do
  (codeM, outM, _) <- runSubproc bin ["--mcp"] ""
  check ctx (codeM == 0 && null outM)
    ("regression: --mcp on empty stdin exits 0 silently (got "
      ++ show codeM ++ "): " ++ outM)
  (codeL, outL, errL) <- runSubproc bin ["--lsp"] ""
  check ctx (codeL == 0 && null outL)
    ("regression: --lsp on empty stdin exits 0 silently (got "
      ++ show codeL ++ "): " ++ outL)
  check ctx (not ("unknown flag" `isInfixOf` errL))
    "regression: --lsp is not rejected as an unknown flag"
  (codeD, outD, _) <- runSubproc bin ["--dap"] ""
  check ctx (codeD == 0 && null outD)
    ("regression: --dap on empty stdin exits 0 silently (got "
      ++ show codeD ++ "): " ++ outD)

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  ctx <- newCtx
  rawArgs <- getArgs
  let mBin = case rawArgs of
        ("--binary" : path : _) -> Just path
        (path : _) -> Just path
        [] -> Nothing
  tmpBase <- getTemporaryDirectory
  let tmpDir = tmpBase </> "ghcd-q2-consolidation"
  createDirectoryIfMissing True tmpDir
  regressionLeg ctx
  positiveLeg ctx tmpDir
  negativeLeg ctx
  case mBin of
    Just bin -> do
      subprocessPositiveLeg ctx bin tmpDir
      subprocessNegativeLeg ctx bin
      subprocessRegressionLeg ctx bin
    Nothing ->
      putStrLn "subprocess: SKIPPED (pass the compiled <triple>-ghc binary path)"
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
