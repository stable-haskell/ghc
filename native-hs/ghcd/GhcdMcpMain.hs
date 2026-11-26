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
import Data.List (isSuffixOf, partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hGetLine, hPutStrLn, hSetBuffering, stdin, stdout, isEOF)
import System.Posix.Files (setFileMode, unionFileModes, ownerReadMode, ownerWriteMode)
import GhcDiagnosticsJson
import GhcdMcpCore
import GhcdMcpEpoch
import GhcdMcpHs (HsWorkspace (..), diagnoseHsText, loadHsWorkspace, renderHsLoadError)
import GhcdMcpJsonRpc (RpcEnv (..), dispatch)
import GhcdMcpTools (collectHoles, parseWorkspaceFile, toolNames)
import GhcdMcpTransport
import GhcdMcpTypes

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("--stdio" : rest) -> serveStdio (seedsOf rest)
    ("--listen" : portS : rest) -> case reads portS of
      [(p, "")] -> serveTcp p (seedsOf rest)
      _nonPort -> die ("bad port: " ++ portS)
    ("--uds" : path : rest) -> serveUds path (seedsOf rest)
    ("--diagnostics-json" : file : _) -> emitDiagnostics file
    _usage -> die ("usage: ghcd-mcp (--stdio|--listen PORT|--uds PATH) [--seed FILE]... | --diagnostics-json FILE\ntools: " ++ unwords toolNames)
  where
    seedsOf xs = [f | ("--seed", f) <- pairs xs]
    pairs (a : b : rest) = (a, b) : pairs rest
    pairs _ = []
    die msg = putStrLn msg >> exitFailure

-- | Install seed files as committed base epoch 0. Parsing is pure and
-- in-memory; no disk writes occur (the seed reads are the operator's own
-- inputs, not speculation output). Real @.hs@ seeds load through the
-- real GHC parser (See Note [Real-Haskell workspace loading]) with
-- @H_sem@ seeded from the @.ws@ records; @.ws@ seeds parse exactly as
-- before.
initStore :: [FilePath] -> IO RpcEnv
initStore seeds = do
  store <- newStore
  texts <- mapM (\f -> fmap (\t -> (f, t)) (readFile f)) seeds
  let files = [(f, lines t) | (f, t) <- texts]
      (hsTexts, wsTexts) = partition (\(f, _t) -> ".hs" `isSuffixOf` f) texts
      step :: Map SymId DeclRecord -> (FilePath, String) -> Map SymId DeclRecord
      step m (p, t) =
        foldl (\acc (k, v) -> Map.insert k v acc) m (parseWorkspaceFile (WorkspaceFile p (lines t)) m)
      mWs = foldl step Map.empty wsTexts
  eHs <- loadHsWorkspace Nothing hsTexts
  mHs <- case eHs of
    Left err -> putStrLn ("seed " ++ renderHsLoadError err) >> exitFailure
    Right ws -> pure (Map.fromList (hswDecls ws))
  let m0 = Map.union mWs mHs
  _ <- baseEpoch store files (Map.toList m0)
  pure (RpcEnv store)

serveStdio :: [FilePath] -> IO ()
serveStdio seeds = do
  hSetBuffering stdin LineBuffering
  hSetBuffering stdout LineBuffering
  env <- initStore seeds
  let loop = do
        done <- isEOF
        if done
          then pure ()
          else do
            line <- hGetLine stdin
            resp <- dispatch env line
            case resp of
              Just r -> hPutStrLn stdout r
              Nothing -> pure ()
            loop
  loop

serveConn :: RpcEnv -> FdSock -> IO ()
serveConn env conn = do
  let loop = do
        mline <- recvLine conn
        case mline of
          Nothing -> pure ()
          Just line -> do
            resp <- dispatch env line
            case resp of
              Just r -> sendLine conn r >> loop
              Nothing -> loop
  loop
  closeSock conn

serveTcp :: Int -> [FilePath] -> IO ()
serveTcp port seeds = do
  env <- initStore seeds
  r <- bindTcpLoopback port
  case r of
    Left e -> putStrLn ("listen: " ++ e) >> exitFailure
    Right ls -> do
      putStrLn ("ghcd-mcp listening on 127.0.0.1:" ++ show port)
      let loop = do
            c <- acceptConn ls
            case c of
              Left _acceptErr -> loop
              Right conn -> forkIO (serveConn env conn) >> loop
      loop

serveUds :: FilePath -> [FilePath] -> IO ()
serveUds path seeds = do
  env <- initStore seeds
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
              Right conn -> forkIO (serveConn env conn) >> loop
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
  text <- readFile file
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
