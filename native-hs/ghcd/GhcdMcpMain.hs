-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | @ghcd --mcp@ server entry point plus the batch
-- @ghc --diagnostics=json@ JSONL emitter (PRD §5.6, same schema).
--
-- Usage:
--
-- > ghcd-mcp --stdio [--seed FILE]...
-- > ghcd-mcp --listen PORT [--seed FILE]...      # TCP, 127.0.0.1 only
-- > ghcd-mcp --uds PATH [--seed FILE]...         # UDS, mode 0600
-- > ghcd-mcp --diagnostics-json FILE             # batch JSONL emitter
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, finally, try)
import Data.List (isSuffixOf, partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hGetChar, hPutStrLn, hSetBuffering, stdin, stdout, stderr)
import System.Posix.Files (setFileMode, unionFileModes, ownerReadMode, ownerWriteMode)
import GHC.Driver.Daemon (seedsOf)
import GhcDiagnosticsJson
import GhcdMcpCore
import GhcdMcpEpoch
import GhcdMcpHs (HsWorkspace (..), diagnoseHsText, loadHsWorkspace, renderHsLoadError)
import Data.Char (isControl)
import GhcdMcpJson (JVal (..))
import GhcdMcpJsonRpc (RpcEnv (..), dispatch)
import GhcdMcpTools (McpInFlight, McpRpcError (..), cancelMcpInFlight
                    , checkMcpRequestEpoch, collectHoles
                    , finishMcpInFlight, mcpCancelTargetId, mcpInFlightCancelled
                    , mcpRebuildStatus, mcpRebuildStatusBound, newMcpInFlight
                    , parseWorkspaceFile, registerMcpInFlight, renderMcpRebuildStatus
                    , renderMcpResult, renderMcpRpcError, requestIdOf
                    , toolNames, validateMcpRequestText)
import GhcdMcpTransport
import GhcdMcpTypes

-- Note [Standalone entry fail-closed contract]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The standalone @ghcd-mcp@ entry accepts exactly the shapes in the
-- module header: one transport flag (@--stdio@, @--listen PORT@,
-- @--uds PATH@) followed only by @--seed FILE@ pairs, or exactly
-- @--diagnostics-json FILE@. Anything else (unknown flags, a dangling
-- @--seed@ without a file, combined extras) is refused fail-closed:
-- 'seedsOf' answers 'Nothing' and the process dies on the usage line
-- without starting any surface, mirroring the unified @ghcd --mcp@
-- refusal (See Note [Unified CLI dispatch] in @GhcdMain@).
--
-- The stdio loop is total over abrupt pipe closes: a throw on read
-- or write ends the loop quietly instead of escaping as an uncaught
-- exception.
-- Seed files are read strictly inside 'try' ('readSeed'), so a
-- missing or unreadable seed is reported on stderr with a nonzero
-- exit before any surface starts; a lazy-IO throw must never escape
-- mid-serve.
--
-- Note [Standalone seeds share the unified classifier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This entry used to carry its own @seedsOf@ copy that accepted any
-- operand after @--seed@: empty, flag-shaped (@--stdio@), NUL or other
-- control characters, repeats, and unbounded pair lists. It now uses
-- 'GHC.Driver.Daemon.seedsOf', so @ghcd-mcp@ and @ghcd --mcp@ refuse
-- exactly the same seed shapes (See Note [Seed operands are file names],
-- Note [Seed operands are well-formed paths] and Note [Seed lists are
-- bounded and duplicate-free] in "GHC.Driver.Daemon").
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("--stdio" : rest) -> case seedsOf rest of
      Just seeds -> serveStdio seeds
      Nothing -> die usageMcp
    ("--listen" : portS : rest) -> case reads portS of
      [(p, "")] | all (\c -> '0' <= c && c <= '9') portS, 1 <= p, p <= 65535 ->
        case seedsOf rest of
          Just seeds -> serveTcp p seeds
          Nothing -> die usageMcp
      _nonPort -> die ("bad port: " ++ portS)
    ("--uds" : path : rest)
      | null path || flagLikeMain path || any isControl path -> die usageMcp
      | otherwise -> case seedsOf rest of
          Just seeds -> serveUds path seeds
          Nothing -> die usageMcp
    ("--diagnostics-json" : [file]) -> emitDiagnostics file
    ("--rebuild-status" : rest) -> emitRebuildStatus rest
    _usage -> die usageMcp
  where
    die msg = putStrLn msg >> exitFailure
    flagLikeMain ('-' : _rest) = True
    flagLikeMain _other = False

-- | One transport frame through the W280-s7c gate (See Note [W280-s7c
-- MCP request schema and epoch errors] in "GhcdMcpTools"): bounded
-- frame + envelope/tool-param schema first, then resident-epoch and
-- daemon-fingerprint resolution; only a passing request reaches
-- 'dispatch'. A refusal is the rendered JSON-RPC error line and
-- mutates nothing.
handleLine :: McpInFlight -> RpcEnv -> String -> IO (Maybe String)
handleLine flight env line = case validateMcpRequestText line of
  Left e -> pure (Just (renderMcpRpcError e))
  Right req -> case mcpCancelTargetId req of
    Just target -> do
      _wasActive <- cancelMcpInFlight flight target
      pure (fmap (\own -> renderMcpResult own JNull) (requestIdOf req))
    Nothing -> do
      chk <- checkMcpRequestEpoch (rpcStore env) req
      case chk of
        Left e -> pure (Just (renderMcpRpcError e))
        Right () -> runRegistered flight env line req

-- | Dispatch one validated, epoch-checked request under the
-- in-flight registry: a pre-cancelled or duplicate active id
-- refuses @-32800@ before dispatch, and a cancel landing during
-- dispatch suppresses the result with the same code (See Note
-- [W281-s7d strict JSON-RPC ids and interleaved cancels] in
-- "GhcdMcpTools"). Anonymous requests register nothing.
runRegistered :: McpInFlight -> RpcEnv -> String -> JVal -> IO (Maybe String)
runRegistered flight env line req = case requestIdOf req of
  Nothing -> dispatch env line
  Just rid -> do
    registered <- registerMcpInFlight flight rid
    if not registered
      then pure (Just (renderMcpRpcError
             (McpRpcError rid (-32800) "request cancelled or duplicate in-flight id")))
      else (do resp <- dispatch env line
               cancelled <- mcpInFlightCancelled flight rid
               pure (if cancelled
                       then Just (renderMcpRpcError
                              (McpRpcError rid (-32800) "request cancelled"))
                       else resp))
             `finally` finishMcpInFlight flight rid

-- | Bounded stdio line reader: at most 'maxMcpFrameBytes' characters
-- are accumulated; a longer line drains (boundedly) to its newline and
-- answers the oversized-frame refusal instead of allocating the whole
-- payload. 'Nothing' is EOF before any character (a final newline-less
-- line still counts, matching 'hGetLine').
readBoundedStdioLine :: IO (Maybe (Either McpRpcError String))
readBoundedStdioLine = go [] 0
  where
    go acc n = do
      mc <- try hGetCharStdio :: IO (Either SomeException Char)
      case mc of
        Left _eof -> pure (if n == 0 then Nothing else Just (Right (reverse acc)))
        Right '\n' -> pure (Just (Right (reverse acc)))
        Right c
          | n + 1 > maxMcpFrameBytes -> drain maxMcpFrameBytes
          | otherwise -> go (c : acc) (n + 1)
    hGetCharStdio = hGetChar stdin
    drain 0 = pure (Just (Left oversizedErr))
    drain k = do
      mc <- try hGetCharStdio :: IO (Either SomeException Char)
      case mc of
        Left _eof -> pure (Just (Left oversizedErr))
        Right '\n' -> pure (Just (Left oversizedErr))
        Right _other -> drain (k - 1)
    oversizedErr = McpRpcError JNull (-32600)
      ("invalid request: oversized frame (limit " ++ show maxMcpFrameBytes ++ " bytes)")

-- | Usage line printed on fail-closed refusal
-- (See Note [Standalone entry fail-closed contract]).
usageMcp :: String
usageMcp =
  "usage: ghcd-mcp (--stdio|--listen PORT|--uds PATH) [--seed FILE]... | --diagnostics-json FILE | --rebuild-status [--daemon-epoch FP] FILE...\ntools: " ++ unwords toolNames

-- | Batch in-process rebuild status (See Note [W278 in-process
-- rebuild status] in 'GhcdMcpTools'): seed epoch 0, optionally bind
-- the presented daemon fingerprint (fail-closed), then print the
-- deterministic module graph + CAS rows. A stale/mismatched handshake
-- dies on stderr with a nonzero exit and prints no status.
emitRebuildStatus :: [String] -> IO ()
emitRebuildStatus args = case parseRebuildArgs args of
  Nothing -> dieR usageMcp
  Just (_mfp0, files) | null files -> dieR usageMcp
  Just (mfp, files) -> do
    env <- initStore files
    bound <- case mfp of
      Nothing -> pure True
      Just fp -> bindStoreFingerprint (rpcStore env) fp
    if not bound
      then dieR "daemon epoch refused: malformed fingerprint"
      else do
        r <- case mfp of
          Just fp -> mcpRebuildStatusBound (rpcStore env) fp 0
          Nothing -> mcpRebuildStatus (rpcStore env) 0
        case r of
          Left e -> dieR e
          Right st -> putStr (renderMcpRebuildStatus st)
  where
    dieR msg = putStrLn msg >> exitFailure
    parseRebuildArgs ("--daemon-epoch" : fp : rest)
      | not (flagLike fp) && all (not . flagLike) rest = Just (Just fp, rest)
      | otherwise = Nothing
    parseRebuildArgs ("--daemon-epoch" : _rest) = Nothing
    parseRebuildArgs files
      | all (not . flagLike) files = Just (Nothing, files)
      | otherwise = Nothing
    flagLike ('-' : _rest) = True
    flagLike _other = False

-- | Install seed files as committed base epoch 0. Parsing is pure and
-- in-memory; no disk writes occur (the seed reads are the operator's own
-- inputs, not speculation output). Real @.hs@ seeds load through the
-- real GHC parser (See Note [Real-Haskell workspace loading]) with
-- @H_sem@ seeded from the @.ws@ records; @.ws@ seeds parse exactly as
-- before.
initStore :: [FilePath] -> IO RpcEnv
initStore seeds = do
  store <- newStore
  texts <- mapM readSeed seeds
  let files = [(f, lines t) | (f, t) <- texts]
      (hsTexts, wsTexts) = partition (\(f, _t) -> ".hs" `isSuffixOf` f) texts
      step :: Map SymId DeclRecord -> (FilePath, String) -> Map SymId DeclRecord
      step m (p, t) = insertSeedPairs m (parseWorkspaceFile (WorkspaceFile p (lines t)) m)
      mWs = applySeedSteps Map.empty wsTexts
      insertSeedPairs acc [] = acc
      insertSeedPairs acc ((k, v) : rest) =
        let acc' = Map.insert k v acc
        in acc' `seq` insertSeedPairs acc' rest
      applySeedSteps acc [] = acc
      applySeedSteps acc (x : xs) =
        let acc' = step acc x
        in acc' `seq` applySeedSteps acc' xs
  eHs <- loadHsWorkspace Nothing hsTexts
  mHs <- case eHs of
    Left err -> putStrLn ("seed " ++ renderHsLoadError err) >> exitFailure
    Right ws -> pure (Map.fromList (hswDecls ws))
  let m0 = Map.union mWs mHs
  _ <- baseEpoch store files (Map.toList m0)
  pure (RpcEnv store)

-- | Strictly read one seed file. The length forces the lazy read, so
-- a missing or unreadable file raises here, inside 'try', and is
-- reported on stderr instead of escaping mid-serve as an uncaught
-- exception. See Note [Standalone entry fail-closed contract].
readSeed :: FilePath -> IO (FilePath, String)
readSeed f = do
  et <- try (do t <- readFile f
                length t `seq` return t) :: IO (Either SomeException String)
  case et of
    Left e -> do
      hPutStrLn stderr ("ghcd-mcp: cannot read input " ++ show f ++ ": " ++ show e)
      exitFailure
    Right t -> return (f, t)

serveStdio :: [FilePath] -> IO ()
serveStdio seeds = do
  hSetBuffering stdin LineBuffering
  hSetBuffering stdout LineBuffering
  env <- initStore seeds
  flight <- newMcpInFlight
  loop flight env
  where
    -- Total over abrupt pipe closes: a throw on read ends the loop
    -- quietly. See Note [Standalone entry fail-closed contract].
    loop :: McpInFlight -> RpcEnv -> IO ()
    loop flight env = do
      mline <- readBoundedStdioLine
      case mline of
        Nothing -> pure ()
        Just (Left e) -> do
          ok <- tryEmitLine (renderMcpRpcError e)
          if ok then loop flight env else pure ()
        Just (Right line) -> do
          resp <- handleLine flight env line
          case resp of
            Just r -> do
              ok <- tryEmitLine r
              if ok then loop flight env else pure ()
            Nothing -> loop flight env
    tryEmitLine s = do
      r <- try (hPutStrLn stdout s) :: IO (Either SomeException ())
      case r of
        Left _e -> pure False
        Right () -> pure True

serveConn :: McpInFlight -> RpcEnv -> FdSock -> IO ()
serveConn flight env conn = do
  let loop = do
        mline <- recvLine conn
        case mline of
          Nothing -> pure ()
          Just line -> do
            resp <- handleLine flight env line
            case resp of
              Just r -> sendLine conn r >> loop
              Nothing -> loop
  loop
  closeSock conn

serveTcp :: Int -> [FilePath] -> IO ()
serveTcp port seeds = do
  env <- initStore seeds
  flight <- newMcpInFlight
  r <- bindTcpLoopback port
  case r of
    Left e -> putStrLn ("listen: " ++ e) >> exitFailure
    Right ls -> do
      putStrLn ("ghcd-mcp listening on 127.0.0.1:" ++ show port)
      let loop = do
            c <- acceptConn ls
            case c of
              Left _acceptErr -> loop
              Right conn -> forkIO (serveConn flight env conn) >> loop
      loop

serveUds :: FilePath -> [FilePath] -> IO ()
serveUds path seeds = do
  env <- initStore seeds
  flight <- newMcpInFlight
  r <- bindUds path
  case r of
    Left e -> putStrLn ("listen: " ++ e) >> exitFailure
    Right ls -> do
      setFileMode path (unionFileModes ownerReadMode ownerWriteMode)
      putStrLn ("ghcd-mcp listening on " ++ path ++ " (0600)")
      let loop = do
            c <- acceptConn ls
            case c of
              Left _acceptErr -> loop
              Right conn -> forkIO (serveConn flight env conn) >> loop
      loop

-- ---------------------------------------------------------------------------
-- Batch JSONL emitter
-- ---------------------------------------------------------------------------

-- | Diagnose a workspace-format file and print deterministic JSONL.
-- | Batch-diagnose one file: real @.hs@ files go through the real GHC
-- parser (See Note [Real-Haskell workspace loading]), @.ws@ files
-- through the miniature checker below.
emitDiagnostics :: FilePath -> IO ()
emitDiagnostics file = do
  (_f, text) <- readSeed file
  if ".hs" `isSuffixOf` file
    then do
      diags <- diagnoseHsText file text
      putStr (renderJsonl diags)
    else putStr (renderJsonl (diagnoseFile file (lines text)))

diagnoseFile :: FilePath -> [String] -> [Diagnostic]
diagnoseFile file ls = concatMap (diagnosePair sigs topTypes) defs
  where
    numbered = zip [1 ..] ls
    sigs = [(name, (ln, sig)) | (ln, l) <- numbered, ("sig", name, sig) <- [parseSigLine l]]
    defs = [(ln, l) | (ln, l) <- numbered, isDefLine l]
    topTypes = [(n, parseSig s) | (n, (_, s)) <- sigs]
    parseSigLine l = case words l of
      ("sig" : name : "::" : rest) -> ("sig", name, unwords rest)
      _nonSig -> ("", "", "")
    isDefLine l = case words l of
      ("def" : _name : _rest) -> True
      _nonDef -> False
    diagnosePair sigList tenv (ln, l) = case words l of
      ("def" : name : rest) ->
        let (params, bodyStr) = splitDef rest
            defSp = Span file ln 1 ln (length l + 1)
        in case lookup name sigList of
          Nothing ->
            [ Diagnostic GhcMissingSig SevWarning file defSp
                ("missing top-level signature for " ++ name) Nothing Nothing []
                [FixEdit file defSp ("sig " ++ name ++ " :: Int -> Int\n" ++ l) 0]
            ]
          Just (sigLn, sigStr) ->
            let sig = parseSig sigStr
                sigSp = Span file sigLn 1 sigLn (length sigStr + 1)
                (argTs, resT) = splitTop sig
            in if length argTs /= length params
               then [ Diagnostic GhcArityMismatch SevError file defSp
                        ("arity mismatch for " ++ name) (Just sigStr)
                        (Just ("params: " ++ unwords params)) []
                        [FixEdit file defSp l 0]
                    ]
               else case parseExpr bodyStr of
                 Left e ->
                   [ Diagnostic GhcUnboundVar SevError file defSp
                       ("cannot parse body of " ++ name ++ ": " ++ e) (Just sigStr) Nothing []
                       [FixEdit file defSp ("def " ++ name ++ " " ++ unwords params ++ " = 0") 0]
                   ]
                 Right body ->
                   let env = Map.fromList (tenv ++ zip params argTs)
                       holes = collectHoles env body resT
                   in case checkDecl (Map.fromList tenv) params body sig of
                     Left te ->
                       [ Diagnostic GhcTypeMismatch SevError file defSp
                           ("type mismatch in " ++ name ++ ": " ++ teNote te)
                           (Just (teExpected te)) (Just (teActual te))
                           [(v, sigVarSpan sigStr sigSp v) | v <- sigTypeVars sig]
                           [ FixAstPatch name (symIdOf "main" "Main" name NsValue) (canonExpr body) 0
                           , FixEdit file defSp ("def " ++ name ++ " " ++ unwords params ++ " = 0") 1
                           ]
                       ]
                     Right ()
                       | null holes -> gateDiags name defSp bodyStr
                       | otherwise -> map (holeDiag name defSp sigStr) holes ++ gateDiags name defSp bodyStr
      _nonDef -> []
    splitDef toks = case break (== "=") toks of
      (params, "=" : bodyToks) -> (params, unwords bodyToks)
      (params, _noBody) -> (params, "")
    splitTop (TFun a r) = let (as, res) = splitTop r in (a : as, res)
    splitTop t = ([], t)
    holeDiag name defSp sigStr (i, want, _) =
      let hid = "h" ++ show (i :: Int)
      in Diagnostic GhcHoleFound SevWarning file defSp
        ("typed hole " ++ hid ++ " in " ++ name) (Just (canonSig want)) Nothing
        [(v, sigVarSpan sigStr defSp v) | v <- sigTypeVars (parseSig sigStr)]
        [ FixEdit file defSp ("def " ++ name ++ " = 0 -- " ++ hid) 0
        , FixAstPatch name (symIdOf "main" "Main" name NsValue) ("(fill " ++ hid ++ " 0)") 1
        ]
    gateDiags name defSp bodyStr = case checkEditPure bodyStr (spanStartLine defSp) of
      Left rej ->
        [ Diagnostic GhcImpurityBlocked SevError file defSp
            ("impurity gate refusal in " ++ name ++ ": " ++ rejSymbol rej)
            Nothing Nothing []
            [FixEdit file defSp ("-- blocked: " ++ show (rejCategory rej)) 0]
        ]
      Right () -> []
