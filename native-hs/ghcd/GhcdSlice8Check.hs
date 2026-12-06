-- SPDX-License-Identifier: Apache-2.0
-- | Slice 8 verification for @ghcd@: cross-module @textDocument@
-- queries plus workspace diagnostics and the matching @--mcp@
-- symbol-references query.
--
-- The cross-module half pins the 'LspServer' 'Workspace' projections
-- ('workspaceDefinitionAt', 'workspaceReferencesAt', the
-- scope-filtered 'workspaceCompletionAt', 'workspaceDiagnosticsFor'):
-- a use site of an imported binder routes to the defining file,
-- references union every file's defining spans and reference sites,
-- completion proposes only in-scope binders with signature detail, and
-- unknown files, non-positive lines, negative columns, dead positions
-- and dangling imports all fail closed. The fixtures are real
-- extracted decls: the sources parse through the real GHC 9.14 parser
-- ('GhcParserExtractor.parseHsUnitGhc') and lower to 'Decl', so no
-- hand-written corpus stands in for the parser on this path. The repair
-- probe times definition, references and completion over a 200-module
-- chain (p50 < 2 ms, p99 < 8 ms). The @--mcp@ half pins
-- 'mcpSymbolReferencesAt' over a really parsed epoch: a position
-- inside a declaration resolves its callers and callees, while unknown
-- files and invalid positions refuse.
--
-- See Note [Slice 8 cross-module completion and find-references] (in
-- LspServer) and Note [Slice 8 MCP symbol-references query] (in
-- GhcdMcpTools).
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
import SidecarShard (FileId)
import GhcdMcpEpoch (EpochId, EpochStore, baseEpoch, lookupEpoch,
                     newStore)
import GhcdMcpHs (hswDecls, loadHsWorkspace)
import GhcdMcpTools (mcpSymbolReferencesAt)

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

ghostSrc :: String
ghostSrc = "module GhostUser where\nimport Ghost\nguse :: Int\nguse = 1\n"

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

-- | One timed cross-module roundtrip: definition, references and
-- completion at a hitting position. Returns elapsed milliseconds.
benchQuery :: Workspace -> FileId -> (Int, Int) -> IO Double
benchQuery ws f (l, c) = do
  t0 <- getCurrentTime
  let defs = workspaceDefinitionAt ws f l c
      refs = workspaceReferencesAt ws f l c
      comps = workspaceCompletionAt ws f "f"
      n = length defs + length refs + length comps
  n `seq` do
    t1 <- getCurrentTime
    return (realToFrac (diffUTCTime t1 t0) * 1000)

-- | Workspace pins over the Lib/App/Solo workspace: file 1 is Lib,
-- file 2 is App (importing Lib), file 3 is Solo (unrelated).
runWorkspacePins :: Counter -> Workspace -> IO ()
runWorkspacePins ref ws = do
  -- Cross-module definition: a use site of @inc@ in App routes to Lib.
  case findDefHit ws 2 1 of
    Nothing -> do
      check ref "slice8-def-xmod" False
      check ref "slice8-refs-xmod" False
    Just (l, c) -> do
      let defs = workspaceDefinitionAt ws 2 l c
      check ref "slice8-def-xmod"
        (not (null [() | (f, _dl, _dc) <- defs, f == 1]))
      let refs = workspaceReferencesAt ws 2 l c
          files = sort (nub [f | (f, _rl, _rc) <- refs])
      checkEq ref "slice8-refs-xmod" [1, 2] files

  -- Scope-filtered completion: App sees its own binder plus the
  -- imported @inc@, never the unrelated @solo@; signature detail
  -- renders from the defining world.
  let labels pre = sort [n | (n, _d, _e) <- workspaceCompletionAt ws 2 pre]
      detailOf n =
        [d | (m, d, _e) <- workspaceCompletionAt ws 2 "", m == n]
  check ref "slice8-completion-scope"
    ("inc" `elem` labels "" && "use" `elem` labels ""
     && not ("solo" `elem` labels ""))
  check ref "slice8-completion-prefix"
    (labels "u" == ["use"] && labels "zzz-no-such-binder" == [])
  checkEq ref "slice8-completion-detail" ["Int -> Int"] (detailOf "inc")
  checkEq ref "slice8-completion-qualified" ["Lib.inc"]
    (labels "Lib.")
  check ref "slice8-completion-import-proposal"
    (workspaceCompletionAt ws 2 "Ghost.x"
     == [("Ghost.x", "import Ghost", Just "import Ghost\n")])
  check ref "slice8-completion-unknown-file"
    (workspaceCompletionAt ws 9 "u" == [])

  -- Workspace diagnostics: the whole pull equals the per-file pulls;
  -- an unknown file reports none.
  checkEq ref "slice8-diag-workspace"
    (workspaceDiagnostics ws)
    (workspaceDiagnosticsFor ws Nothing)
  check ref "slice8-diag-unknown-file"
    (workspaceDiagnosticsFor ws (Just 9) == [])

  -- Positive boundary: Solo neither leaks out nor leaks in. Its
  -- binder completes locally, and its definition stays home.
  checkEq ref "positive-solo-isolation" ["solo"]
    (sort [n | (n, _d, _e) <- workspaceCompletionAt ws 3 ""])
  check ref "positive-solo-definition" (case findDefHit ws 3 3 of
    Just _hit -> True
    Nothing -> False)

  -- Negative boundary: unknown files, invalid positions, dead
  -- positions, and dangling imports all refuse with empty results.
  check ref "negative-unknown-file"
    (workspaceDefinitionAt ws 9 1 1 == []
     && workspaceReferencesAt ws 9 1 1 == []
     && workspaceDiagnosticsFor ws (Just 9) == [])
  check ref "negative-bad-pos"
    (workspaceDefinitionAt ws 2 0 1 == []
     && workspaceDefinitionAt ws 2 (-1) 3 == []
     && workspaceDefinitionAt ws 2 1 (-1) == []
     && workspaceReferencesAt ws 2 0 0 == []
     && workspaceReferencesAt ws 2 2 (-4) == [])
  check ref "negative-dead-pos"
    (workspaceDefinitionAt ws 2 99 1 == []
     && workspaceReferencesAt ws 2 99 1 == [])
  let libDecl = Decl
        { declName = "inc"
        , declSig = Just "Int -> Int"
        , declSigStatus = SigComplete
        , declKindElab = True
        , declBody = "x"
        , declFixity = Nothing
        , declFootprint = []
        , declIsHeader = False
        , declIsInstance = False
        , declCompleteOnly = False
        }
      ghostDecl = Decl
        { declName = "guse"
        , declSig = Just "Int"
        , declSigStatus = SigComplete
        , declKindElab = True
        , declBody = "1"
        , declFixity = Nothing
        , declFootprint = []
        , declIsHeader = False
        , declIsInstance = False
        , declCompleteOnly = False
        }
      ghostWs = buildWs [(libSrc, [libDecl], [])
                        , (ghostSrc, [ghostDecl], [])]
  check ref "negative-dangling-import"
    (sort [n | (n, _d, _e) <- workspaceCompletionAt ghostWs 2 ""]
     == ["guse"]
     && workspaceDirtyFiles ghostWs 2 True == [2])

-- | Load the Lib/App sources through the real GHC parser into a
-- resident epoch for the MCP position pins.
loadMcpEpoch :: IO (Maybe (MVar EpochStore, EpochId))
loadMcpEpoch = do
  ews <- loadHsWorkspace Nothing [(libPath, libSrc), (appPath, appSrc)]
  case ews of
    Left _err -> return Nothing
    Right hsw -> do
      store <- newStore
      eid <- baseEpoch store [(libPath, lines libSrc)
                             , (appPath, lines appSrc)] (hswDecls hsw)
      return (Just (store, eid))

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)

  -- Real extracted decls drive the index: the three sources parse
  -- through the real GHC 9.14 parser and lower to checker decls.
  eMods <- parseHsUnitGhc Nothing
    [(libPath, libSrc), (appPath, appSrc), (soloPath, soloSrc)]
  case eMods of
    Left err -> do
      check ref "slice8-real-extract-parses" False
      hPutStrLn stderr ("  parse failed: " ++ show err)
    Right mods -> do
      let names = sort [Surf.modName m | m <- mods]
      checkEq ref "slice8-real-extract" ["App", "Lib", "Solo"] names
      let byName = Map.fromList [(Surf.modName m, lowerModule m)
                                | m <- mods]
      case (Map.lookup "Lib" byName, Map.lookup "App" byName,
            Map.lookup "Solo" byName) of
        (Just (libDs, libCs), Just (appDs, appCs),
         Just (soloDs, soloCs)) -> do
          checkEq ref "slice8-real-extract-lib" ["inc"]
            (sort [declName d | d <- libDs])
          checkEq ref "slice8-real-extract-app" ["use"]
            (sort [declName d | d <- appDs])
          checkEq ref "slice8-real-extract-solo" ["solo"]
            (sort [declName d | d <- soloDs])
          let ws = buildWs [(libSrc, libDs, libCs)
                           , (appSrc, appDs, appCs)
                           , (soloSrc, soloDs, soloCs)]
          runWorkspacePins ref ws
        (_lib, _app, _solo) -> check ref "slice8-real-extract-modules" False

  -- Repair latency: 51 chained cross-module roundtrips over a
  -- 200-module workspace hold p50 < 2 ms / p99 < 8 ms.
  let bigWs = buildWs [chainTriple i | i <- [1 .. (200 :: Int)]]
  case findDefHit bigWs 200 199 of
    Nothing -> check ref "slice8-repair-hit" False
    Just hit -> do
      check ref "slice8-repair-hit" True
      samples <- mapM (\_r -> benchQuery bigWs 200 hit) [1 .. (51 :: Int)]
      let ordered = sort samples
      case (atIx ordered 25, atIx ordered 50) of
        (Just median, Just p99) -> do
          putStrLn ("info - slice8-query-ms-median=" ++ show median)
          putStrLn ("info - slice8-query-ms-p99=" ++ show p99)
          check ref "slice8-repair-p50" (median < 2.0)
          check ref "slice8-repair-p99" (p99 < 8.0)
        (Nothing, _p99) -> check ref "slice8-repair-samples" False
        (_median, Nothing) -> check ref "slice8-repair-samples" False

  -- MCP symbol-references over a really parsed epoch.
  eStore <- loadMcpEpoch
  case eStore of
    Nothing -> check ref "slice8-mcp-epoch" False
    Just (store, epHits) -> do
      check ref "slice8-mcp-epoch" True
      mep <- lookupEpoch store epHits
      case mep of
        Nothing -> check ref "slice8-mcp-position" False
        Just ep -> do
          let hits = concatMap (\(l, c) ->
                        case mcpSymbolReferencesAt ep libPath l c 4 of
                          Just r -> [r]
                          Nothing -> [])
                    (probesIn 5 24)
          case hits of
            ((name, callers, _callees) : _rest) -> do
              checkEq ref "slice8-mcp-position" "inc" name
              check ref "slice8-mcp-callers"
                ("use" `elem` [c | (c, _sp) <- callers])
            [] -> check ref "slice8-mcp-position" False
          check ref "negative-mcp-unknown-file"
            (mcpSymbolReferencesAt ep "Ghost.hs" 1 1 4 == Nothing)
          check ref "negative-mcp-bad-pos"
            (mcpSymbolReferencesAt ep libPath 0 0 4 == Nothing
             && mcpSymbolReferencesAt ep libPath (-1) 2 4 == Nothing
             && mcpSymbolReferencesAt ep libPath 99 0 4 == Nothing)

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show passed ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
