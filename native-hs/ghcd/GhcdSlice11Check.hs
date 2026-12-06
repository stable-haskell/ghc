-- SPDX-License-Identifier: Apache-2.0
-- | Slice 11 verification for @ghcd@: home-workspace
-- @workspace/symbol@, @textDocument/documentSymbol@ and
-- @callHierarchy/prepare/incomingCalls/outgoingCalls@, with the
-- matching @--mcp@ symbol, document and call-hierarchy tools.
--
-- The engine half pins the 'LspServer' 'Workspace' projections
-- ('workspaceSymbol', 'workspaceDocumentSymbols',
-- 'workspaceCallPrepare', 'workspaceCallIncoming' and
-- 'workspaceCallOutgoing' over 'SidecarShard.sortedDefSpans'):
-- substring search routes through the binder directory to the
-- defining file with deterministic @(binder, file, line, col)@
-- ordering, document symbols answer per-file bounding boxes with
-- data-driven kinds sorted by position, and prepare/incoming/outgoing
-- resolve the cursor and follow the real checker call edges across
-- home modules. Unknown files, invalid positions, dead positions,
-- empty queries and unknown binders refuse fail-closed with no
-- partial mutation (all five are pure queries returning no
-- 'Workspace'). The fixtures are real extracted decls: the sources
-- parse through the real GHC 9.14 parser
-- ('GhcParserExtractor.parseHsUnitGhc') and lower to checker 'Decl',
-- so no hand-written corpus stands in for the parser on this path.
-- The repair probe times 51 chained cross-module
-- symbol-plus-document-plus-call roundtrips over a 200-module
-- workspace (p50 < 2 ms, p99 < 8 ms). The @--mcp@ half pins
-- 'GhcdMcpTools.mcpWorkspaceSymbol', 'mcpDocumentSymbols',
-- 'mcpCallPrepare', 'mcpCallIncoming' and 'mcpCallOutgoing' over a
-- really parsed epoch, with the same refusal taxonomy.
--
-- INV-QUAL-007 triad mapping (all legs live in this module):
--
-- * regression: the exact previously-missing Slice 11 behaviours now
--   report (every @slice11-@ pin); the real-extract parse still
--   reproduces the module inventory.
-- * positive (+): substring search routes to defining files in
--   deterministic order, document symbols answer per-file ranges with
--   data-driven kinds, prepare agrees with goto-definition routing,
--   incoming lists every home caller, outgoing lists every home
--   callee, empty outgoing answers @[]@, and the MCP epoch answers
--   the same inventory; 51 chained 200-module roundtrips hold
--   p50 < 2 ms / p99 < 8 ms.
-- * negative (-): unknown files, invalid positions, dead positions,
--   empty queries, unknown binders and MCP-side unknowns all refuse
--   fail-closed with stable codes, and refused or successful queries
--   never mutate the workspace.
--
-- See Note [Slice 11 workspace symbol search, document symbols and
-- call hierarchy] (in LspServer) and Note [Slice 11 MCP symbol
-- search, document symbols and call hierarchy] (in GhcdMcpTools).
module Main (main) where

import Control.Concurrent.MVar (MVar)
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified SurfaceSyntax as Surf
import GhcParserExtractor (parseHsUnitGhc)
import IncrementalChecker
import LspServer
import SidecarShard (FileId, sortedDefSpans)
import GhcdMcpEpoch (EpochId, EpochStore, baseEpoch, lookupEpoch,
                     newStore)
import GhcdMcpHs (hswDecls, loadHsWorkspace)
import GhcdMcpTools (mcpCallIncoming, mcpCallOutgoing, mcpCallPrepare,
                     mcpDocumentSymbols, mcpWorkspaceSymbol)
import GreenCst (docName)

-- ------------------------------------------------------------ harness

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

-- | Total list index: 'Nothing' outside the slice (no partial '!!').
atIx :: [a] -> Int -> Maybe a
atIx [] _ = Nothing
atIx (x : xs) n
  | n <= 0 = Just x
  | otherwise = atIx xs (n - 1)

-- ------------------------------------------------------------ fixtures

libPath :: String
libPath = "Lib.hs"

libSrc :: String
libSrc = "module Lib where\ninc :: Int -> Int\ninc x = x\n"

appPath :: String
appPath = "App.hs"

appSrc :: String
appSrc = "module App where\nimport Lib\nuse :: Int -> Int\nuse y = inc y\n"

soloPath :: String
soloPath = "Solo.hs"

soloSrc :: String
soloSrc = "module Solo where\nsolo :: Int\nsolo = 1\n"

multiPath :: String
multiPath = "Multi.hs"

multiSrc :: String
multiSrc = "module Multi where\nb2 :: Int\nb2 = 2\na1 :: Int\na1 = 1\n"

-- | Total surface-type renderer for signature detail.
renderTy :: Surf.Ty -> String
renderTy t = case t of
  Surf.TVar v -> v
  Surf.TCon c -> c
  Surf.TApp a b -> renderTy a ++ " " ++ renderTy b
  Surf.TFun a b -> renderTy a ++ " -> " ++ renderTy b
  Surf.TList a -> "[" ++ renderTy a ++ "]"
  Surf.TForall vs b -> "forall " ++ unwords vs ++ ". " ++ renderTy b

-- | Lower one extracted module to checker decls plus intra-module
-- call edges. Only value bindings feed the index; signatures merge
-- into their binding. Total: empty clause lists lower to @0@.
lowerModule :: Surf.Module -> ([Decl], [(String, String)])
lowerModule m =
  let decls = Surf.modDecls m
      sigs = [(n, t) | Surf.DSig n t <- decls]
      vals = [(n, cs) | Surf.DVal n cs <- decls]
      binders = [n | (n, _cs) <- vals]
      sigOf n = case lookup n sigs of
        Just t -> Just (renderTy t)
        Nothing -> Nothing
      mkDecl (n, cs) = Decl
        { declName = n
        , declSig = sigOf n
        , declSigStatus = case sigOf n of
            Just _s -> SigComplete
            Nothing -> SigPartial
        , declKindElab = True
        , declBody = show (lowerBody cs)
        , declFixity = Nothing
        , declFootprint = []
        , declIsHeader = False
        , declIsInstance = False
        , declCompleteOnly = False
        }
      mkCalls (n, cs) =
        nub [(n, c) | (_q, c) <- concatMap (Surf.exprFreeVars . snd) cs
                    , c /= n, c `elem` binders]
  in (map mkDecl vals, concatMap mkCalls vals)

lowerBody :: [([Surf.Pat], Surf.Expr)] -> Surf.Expr
lowerBody cs = case cs of
  [] -> Surf.ELit (Surf.LInt 0)
  -- See Note [Empty-clause refusal] in GhcdMcpHs: 'lowerClauses'
  -- answers 'Left' only on @[]@ (handled above), so the 'Left' arm
  -- below is unreachable; it stays total by lowering to @0@.
  _cs -> case Surf.lowerClauses cs of
    Right body -> body
    Left _refusal -> Surf.ELit (Surf.LInt 0)

-- | Build a workspace from @(source, decls, calls)@ triples in
-- 'FileId' order.
buildWs :: [(String, [Decl], [(String, String)])] -> Workspace
buildWs mods = foldr addOne emptyWorkspace (zip [1 ..] mods)
  where
    addOne (f, (src, ds, cs)) ws = workspaceAddFile ws f src [] ds cs []

-- | Candidate cursor positions over the first lines and columns.
probesIn :: Int -> Int -> [(Int, Int)]
probesIn nLines nCols = [(l, c) | l <- [1 .. nLines], c <- [0 .. nCols]]

-- | First probe in one file whose definition routes to another file.
findDefHit :: Workspace -> FileId -> FileId -> Maybe (Int, Int)
findDefHit ws fromF toF =
  case [(l, c) | (l, c) <- probesIn 8 48
               , (f, _dl, _dc) <- workspaceDefinitionAt ws fromF l c
               , f == toF] of
    (hit : _rest) -> Just hit
    [] -> Nothing

-- | 200-module import chain: each module imports its predecessor and
-- uses its binder, so every mid-chain use site resolves cross-module.
chainTriple :: Int -> (String, [Decl], [(String, String)])
chainTriple i
  | i <= 1 = ("module M1\nf1 = 1\n"
             , [mkVal "f1" "1"] , [])
  | otherwise =
      let prev = "f" ++ show (i - 1)
          cur = "f" ++ show i
      in ("module M" ++ show i ++ "\nimport M" ++ show (i - 1) ++ "\n"
          ++ cur ++ " = " ++ prev ++ "\n"
         , [mkVal cur prev], [(cur, prev)])
  where
    mkVal n body = Decl
      { declName = n
      , declSig = Nothing
      , declSigStatus = SigPartial
      , declKindElab = True
      , declBody = body
      , declFixity = Nothing
      , declFootprint = []
      , declIsHeader = False
      , declIsInstance = False
      , declCompleteOnly = False
      }

-- | One timed cross-module roundtrip: symbol search, document
-- symbols, prepare, incoming and outgoing at a hitting position.
-- Returns elapsed milliseconds.
benchSymbol :: Workspace -> FileId -> (Int, Int) -> IO Double
benchSymbol ws f (l, c) = do
  t0 <- getCurrentTime
  let syms = workspaceSymbol ws "f"
      docs = workspaceDocumentSymbols ws f
      prep = workspaceCallPrepare ws f l c
      incoming = case prep of
        Just (_df, b, _sl, _sc) -> workspaceCallIncoming ws b
        Nothing -> []
      outgoing = case prep of
        Just (_df, b, _sl, _sc) -> workspaceCallOutgoing ws b
        Nothing -> []
      n = length (show syms) + length (show docs)
          + length (show prep)
          + length (show incoming) + length (show outgoing)
  n `seq` do
    t1 <- getCurrentTime
    return (realToFrac (diffUTCTime t1 t0) * 1000)

-- | Workspace pins over the Lib/App/Solo/Multi workspace: file 1 is
-- Lib, file 2 is App (importing Lib), file 3 is Solo (unrelated),
-- file 4 is Multi (two binders for order pins).
runWorkspacePins :: Counter -> Workspace -> IO ()
runWorkspacePins ref ws = do
  -- Substring search routes through the binder directory to the
  -- defining file, sorted by (binder, file).
  checkEq ref "slice11-symbol-xmod"
    [(1, "inc")]
    [(f, b) | (f, b, _sl, _sc) <- workspaceSymbol ws "inc"]
  checkEq ref "slice11-symbol-order"
    [(3, "solo"), (2, "use")]
    [(f, b) | (f, b, _sl, _sc) <- workspaceSymbol ws "s"]
  check ref "positive-symbol-determinism"
    (workspaceSymbol ws "s" == workspaceSymbol ws "s"
     && workspaceSymbol ws "inc" == workspaceSymbol ws "inc")
  -- Empty and unknown queries answer @[]@ (fail closed).
  check ref "negative-symbol-bad-query"
    (workspaceSymbol ws "" == []
     && workspaceSymbol ws "zzz-no-such-binder" == [])
  -- Document symbols answer per-file binder ranges; unknown files
  -- answer 'Nothing'.
  case workspaceDocumentSymbols ws 1 of
    Just rows -> do
      checkEq ref "positive-doc-symbols" ["inc"]
        [b | (b, _k, _sl, _sc, _el, _ec) <- rows]
      check ref "positive-doc-kind"
        (all (\(_b, k, _sl, _sc, _el, _ec) -> k == 12 || k == 13) rows)
    Nothing -> do
      check ref "positive-doc-symbols" False
      check ref "positive-doc-kind" False
  case workspaceDocumentSymbols ws 4 of
    Just rows -> checkEq ref "positive-doc-order" ["b2", "a1"]
      [b | (b, _k, _sl, _sc, _el, _ec) <- rows]
    Nothing -> check ref "positive-doc-order" False
  check ref "negative-doc-unknown-file"
    (workspaceDocumentSymbols ws 9 == Nothing)
  -- Call prepare agrees with goto-definition routing; incoming lists
  -- the home caller, outgoing lists the home callee.
  case findDefHit ws 2 1 of
    Nothing -> do
      check ref "slice11-call-prepare" False
      check ref "positive-call-incoming" False
      check ref "positive-call-outgoing" False
    Just (l, c) -> do
      -- Prepare resolves the same deterministic definition start as
      -- the symbol search (both read 'sortedDefSpans' head-first).
      let wantPrep = case workspaceSymbol ws "inc" of
            ((f, _b, dl, dc) : _) -> Just (f, "inc", dl, dc)
            [] -> Nothing
      checkEq ref "slice11-call-prepare" wantPrep
        (workspaceCallPrepare ws 2 l c)
      checkEq ref "positive-call-incoming" [(2, "use")]
        [(f, b) | (f, b, _sl, _sc) <- workspaceCallIncoming ws "inc"]
      checkEq ref "positive-call-outgoing" [(1, "inc")]
        [(f, b) | (f, b, _sl, _sc) <- workspaceCallOutgoing ws "use"]
      check ref "positive-call-empty-outgoing"
        (workspaceCallOutgoing ws "inc" == []
         && workspaceCallIncoming ws "solo" == [])
      -- Zero partial mutation: repeated queries agree and navigation
      -- is unchanged.
      let defsBefore =
            [(f, dl, dc) | (pl, pc) <- probesIn 5 24
                         , (f, dl, dc) <- workspaceDefinitionAt ws 2 pl pc]
          prepAgain = workspaceCallPrepare ws 2 l c
          defsAfter =
            [(f, dl, dc) | (pl, pc) <- probesIn 5 24
                         , (f, dl, dc) <- workspaceDefinitionAt ws 2 pl pc]
      check ref "negative-call-no-mutation"
        (prepAgain == workspaceCallPrepare ws 2 l c
         && defsBefore == defsAfter)
  -- Unknown files, invalid positions, dead positions and unknown
  -- binders refuse fail-closed.
  check ref "negative-call-unknown-file"
    (workspaceCallPrepare ws 9 1 1 == Nothing)
  check ref "negative-call-bad-pos"
    (workspaceCallPrepare ws 2 0 1 == Nothing
     && workspaceCallPrepare ws 2 (-1) 3 == Nothing)
  check ref "negative-call-dead-pos"
    (workspaceCallPrepare ws 2 99 1 == Nothing)
  check ref "negative-call-unknown-symbol"
    (workspaceCallIncoming ws "zzz-no-such-binder" == []
     && workspaceCallOutgoing ws "zzz-no-such-binder" == [])
  -- Multi isolation: Solo's callers stay empty and its document
  -- symbols stay in file 3.
  case workspaceDocumentSymbols ws 3 of
    Just rows -> checkEq ref "positive-call-solo-isolation" ["solo"]
      [b | (b, _k, _sl, _sc, _el, _ec) <- rows]
    Nothing -> check ref "positive-call-solo-isolation" False

-- | Direct 'SidecarShard.sortedDefSpans' pin over a single-file
-- server: every definition span carrying the binder, sorted, with
-- the stable module-plus-binder key.
runShardPin :: Counter -> String -> [Decl] -> [(String, String)] -> IO ()
runShardPin ref src decls calls =
  let srv = newServerAt 1 src [] decls calls []
      sym = mkSym (docName (srvDoc srv)) "inc"
      spans = sortedDefSpans (srvIndex srv) sym
  in check ref "slice11-shard-spans"
       (not (null spans)
        && spans == sort spans
        && all (\(f, _s) -> f == 1) spans)

-- | Load the Lib/App sources through the real GHC parser into a
-- resident epoch for the MCP symbol/document/call pins.
loadMcpEpoch :: IO (Maybe (MVar EpochStore, EpochId))
loadMcpEpoch = do
  ews <- loadHsWorkspace Nothing [(libPath, libSrc), (appPath, appSrc)]
  case ews of
    Left _err -> return Nothing
    Right hsw -> do
      store <- newStore
      eid <- baseEpoch store [(libPath, lines libSrc)
                            ,(appPath, lines appSrc)] (hswDecls hsw)
      return (Just (store, eid))

-- | MCP pins over a really parsed epoch.
runMcpPins :: Counter -> MVar EpochStore -> EpochId -> IO ()
runMcpPins ref store epHits = do
  mep <- lookupEpoch store epHits
  case mep of
    Nothing -> do
      check ref "positive-mcp-symbol" False
      check ref "positive-mcp-document" False
      check ref "positive-mcp-prepare" False
      check ref "positive-mcp-incoming" False
      check ref "positive-mcp-outgoing" False
    Just ep -> do
      case mcpWorkspaceSymbol ep "inc" 100 of
        Right hits -> do
          checkEq ref "positive-mcp-symbol" ["inc"]
            (sort [n | (n, _sp) <- hits])
          check ref "positive-mcp-symbol-limit"
            (case mcpWorkspaceSymbol ep "inc" 1 of
               Right [one] -> one `elem` hits
               _otherwise -> False)
        Left _e -> do
          check ref "positive-mcp-symbol" False
          check ref "positive-mcp-symbol-limit" False
      case mcpWorkspaceSymbol ep "use" 100 of
        Right hits -> checkEq ref "positive-mcp-symbol-use" ["use"]
          (sort [n | (n, _sp) <- hits])
        Left _e -> check ref "positive-mcp-symbol-use" False
      case mcpDocumentSymbols ep libPath of
        Just syms -> checkEq ref "positive-mcp-document" ["inc"]
          [n | (n, _sp) <- syms]
        Nothing -> check ref "positive-mcp-document" False
      let hits = concatMap (\(l, c) ->
                    case mcpCallPrepare ep libPath l c of
                      Right r -> [((l, c), r)]
                      Left _e -> [])
                (probesIn 6 40)
      case hits of
        (((_l, _c), (name, _sp)) : _rest) -> do
          checkEq ref "positive-mcp-prepare" "inc" name
          case mcpCallIncoming ep "inc" of
            Right callers -> checkEq ref "positive-mcp-incoming" ["use"]
              (sort [n | (n, _sp) <- callers])
            Left _e -> check ref "positive-mcp-incoming" False
          case mcpCallOutgoing ep "use" of
            Right callees -> checkEq ref "positive-mcp-outgoing" ["inc"]
              (sort [n | (n, _sp) <- callees])
            Left _e -> check ref "positive-mcp-outgoing" False
          check ref "negative-mcp-bad-query"
            (mcpWorkspaceSymbol ep "" 100
               == Left ("symbol-bad-query: "
                        ++ "workspace_symbol needs a non-empty query")
             && mcpCallIncoming ep ""
               == Left ("symbol-bad-query: "
                        ++ "call_incoming needs a non-empty symbol")
             && mcpCallOutgoing ep ""
               == Left ("symbol-bad-query: "
                        ++ "call_outgoing needs a non-empty symbol"))
          check ref "negative-mcp-unknown-symbol"
            (mcpCallIncoming ep "zzz-no-such-binder"
               == Left "symbol-unknown-symbol: unknown symbol: zzz-no-such-binder"
             && mcpCallOutgoing ep "zzz-no-such-binder"
               == Left "symbol-unknown-symbol: unknown symbol: zzz-no-such-binder")
        [] -> do
          check ref "positive-mcp-prepare" False
          check ref "positive-mcp-incoming" False
          check ref "positive-mcp-outgoing" False
          check ref "negative-mcp-bad-query" False
          check ref "negative-mcp-unknown-symbol" False
      check ref "negative-mcp-unknown-file"
        (mcpDocumentSymbols ep "Ghost.hs" == Nothing
         && mcpCallPrepare ep "Ghost.hs" 1 1
              == Left "symbol-unknown-file: unknown file: Ghost.hs")
      check ref "negative-mcp-bad-pos"
        (mcpCallPrepare ep libPath 0 1
           == Left ("symbol-bad-position: "
                    ++ "call_prepare needs a positive line "
                    ++ "and non-negative col")
         && mcpCallPrepare ep libPath (-1) 2
           == Left ("symbol-bad-position: "
                    ++ "call_prepare needs a positive line "
                    ++ "and non-negative col"))
      check ref "negative-mcp-no-symbol"
        (mcpCallPrepare ep libPath 99 1
           == Left ("symbol-no-symbol: no symbol at "
                    ++ libPath ++ ":99:1"))

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)

  -- Real extracted decls drive the index: the four sources parse
  -- through the real GHC 9.14 parser and lower to checker decls.
  eMods <- parseHsUnitGhc Nothing
    [(libPath, libSrc), (appPath, appSrc)
    ,(soloPath, soloSrc), (multiPath, multiSrc)]
  case eMods of
    Left err -> do
      check ref "slice11-real-extract" False
      hPutStrLn stderr ("  parse failed: " ++ show err)
    Right mods -> do
      let names = sort [Surf.modName m | m <- mods]
      checkEq ref "slice11-real-extract"
        ["App", "Lib", "Multi", "Solo"] names
      let byName = Map.fromList [(Surf.modName m, lowerModule m)
                                | m <- mods]
      case (Map.lookup "Lib" byName, Map.lookup "App" byName,
            Map.lookup "Solo" byName, Map.lookup "Multi" byName) of
        (Just (libDs, libCs), Just (appDs, appCs),
         Just (soloDs, soloCs), Just (multiDs, multiCs)) -> do
          checkEq ref "slice11-real-extract-lib" ["inc"]
            (sort [declName d | d <- libDs])
          checkEq ref "slice11-real-extract-app" ["use"]
            (sort [declName d | d <- appDs])
          checkEq ref "slice11-real-extract-solo" ["solo"]
            (sort [declName d | d <- soloDs])
          checkEq ref "slice11-real-extract-multi" ["a1", "b2"]
            (sort [declName d | d <- multiDs])
          let ws = buildWs [(libSrc, libDs, libCs)
                           ,(appSrc, appDs, appCs)
                           ,(soloSrc, soloDs, soloCs)
                           ,(multiSrc, multiDs, multiCs)]
          runWorkspacePins ref ws
          runShardPin ref libSrc libDs libCs
        (_lib, _app, _solo, _multi) -> do
          check ref "slice11-real-extract-lib" False
          check ref "slice11-real-extract-app" False
          check ref "slice11-real-extract-solo" False
          check ref "slice11-real-extract-multi" False

  -- Repair latency: 51 chained cross-module symbol roundtrips over a
  -- 200-module workspace hold p50 < 2 ms / p99 < 8 ms.
  let bigWs = buildWs [chainTriple i | i <- [1 .. (200 :: Int)]]
  case findDefHit bigWs 200 199 of
    Nothing -> check ref "slice11-repair-hit" False
    Just hit -> do
      check ref "slice11-repair-hit" True
      samples <- mapM (\_r -> benchSymbol bigWs 200 hit) [1 .. (51 :: Int)]
      let ordered = sort samples
      case (atIx ordered 25, atIx ordered 50) of
        (Just median, Just p99) -> do
          putStrLn ("info - slice11-query-ms-median=" ++ show median)
          putStrLn ("info - slice11-query-ms-p99=" ++ show p99)
          check ref "slice11-repair-p50" (median < 2.0)
          check ref "slice11-repair-p99" (p99 < 8.0)
        (Nothing, _p99) -> check ref "slice11-repair-samples" False
        (_median, Nothing) -> check ref "slice11-repair-samples" False

  -- MCP symbol search, document symbols and call hierarchy over a
  -- really parsed epoch.
  eStore <- loadMcpEpoch
  case eStore of
    Nothing -> do
      check ref "positive-mcp-symbol" False
      check ref "positive-mcp-document" False
      check ref "positive-mcp-prepare" False
      check ref "positive-mcp-incoming" False
      check ref "positive-mcp-outgoing" False
    Just (store, epHits) -> runMcpPins ref store epHits

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show passed ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
