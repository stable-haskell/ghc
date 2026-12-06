-- SPDX-License-Identifier: Apache-2.0
-- | Slice 10 verification for @ghcd@: scope-aware cross-module
-- @textDocument\/prepareRename@ and @textDocument\/rename@ plus
-- @semanticTokens\/full@ across home modules, with the matching
-- @--mcp@ rename plan and token stream.
--
-- The cross-module half pins the 'LspServer' 'Workspace' projections
-- ('workspacePrepareRename', 'workspaceRename', 'workspaceTokensFull'
-- and 'workspaceTokensDelta' over 'SidecarShard.renameEditSites'): a
-- use site of an imported binder prepares to its defining file and
-- renames every defining and occurrence span across home modules,
-- while foreign (qualified), boot (caller-supplied boot set),
-- reserved\/operator and shadowed-collision targets refuse with the
-- stable 'RenameRefusal' codes and zero partial mutation (both are
-- pure queries returning no 'Workspace'). The fixtures are real
-- extracted decls: the sources parse through the real GHC 9.14 parser
-- ('GhcParserExtractor.parseHsUnitGhc') and lower to checker 'Decl',
-- so no hand-written corpus stands in for the parser on this path.
-- The repair probe times 51 chained cross-module
-- prepare+rename+tokens roundtrips over a 200-module workspace
-- (p50 < 2 ms, p99 < 8 ms). The @--mcp@ half pins
-- 'GhcdMcpTools.mcpPrepareRename', 'mcpRenamePlan' and
-- 'mcpTokensFull' over a really parsed epoch, with the same
-- refusal taxonomy.
--
-- INV-QUAL-007 triad mapping (all legs live in this module):
--
-- * regression: the exact previously-missing Slice 10 behaviours now
--   report (every @slice10-@ pin); the real-extract parse still
--   reproduces the Slice 8 module inventory.
-- * positive (+): cross-module prepare routes to the defining file,
--   rename unions every home-module site, no-op renames agree, Solo
--   stays isolated, full and delta token streams answer with a stable
--   result id, and the MCP plan lists every affected declaration;
--   51 chained 200-module roundtrips hold p50 < 2 ms / p99 < 8 ms.
-- * negative (-): unknown files, invalid positions, dead positions,
--   qualified (foreign) targets, boot-owned binders, reserved and
--   operator spellings, shadowed collisions and MCP-side unknowns all
--   refuse fail-closed with stable codes, and refused or successful
--   plans never mutate the workspace.
--
-- See Note [Slice 10 cross-module rename and semantic tokens] (in
-- LspServer) and Note [Slice 10 MCP rename plan and semantic tokens]
-- (in GhcdMcpTools).
module Main (main) where

import Control.Concurrent.MVar (MVar)
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified SurfaceSyntax as Surf
import GhcParserExtractor (parseHsUnitGhc)
import IncrementalChecker
import LspServer
import SidecarShard (FileId, renameEditSites)
import GhcdMcpEpoch (EpochId, EpochStore, baseEpoch, lookupEpoch,
                     newStore)
import GhcdMcpHs (hswDecls, loadHsWorkspace)
import GhcdMcpTools (McpRenamePlan (..), mcpPrepareRename, mcpRenamePlan,
                     mcpTokensFull)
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
findRenameHit :: Workspace -> FileId -> FileId -> Maybe (Int, Int)
findRenameHit ws fromF toF =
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

-- | One timed cross-module roundtrip: prepare, rename and both token
-- pulls at a hitting position. Returns elapsed milliseconds.
benchRename :: Workspace -> FileId -> (Int, Int) -> IO Double
benchRename ws f (l, c) = do
  t0 <- getCurrentTime
  let prep = workspacePrepareRename ws f l c
      plan = workspaceRename ws f l c "renamed10"
      toks = workspaceTokensFull ws f
      delta = workspaceTokensDelta ws f (Just "epoch-0")
      n = length (show prep) + length (show plan)
            + length (show toks) + length (show delta)
  n `seq` do
    t1 <- getCurrentTime
    return (realToFrac (diffUTCTime t1 t0) * 1000)

-- | Workspace pins over the Lib/App/Solo workspace: file 1 is Lib,
-- file 2 is App (importing Lib), file 3 is Solo (unrelated).
runWorkspacePins :: Counter -> Workspace -> IO ()
runWorkspacePins ref ws = do
  -- Cross-module prepare: a use site of @inc@ in App prepares to
  -- the Lib definition with the binder placeholder.
  case findRenameHit ws 2 1 of
    Nothing -> do
      check ref "slice10-prepare-xmod" False
      check ref "slice10-prepare-range" False
      check ref "positive-rename-xmod" False
    Just (l, c) -> do
      let defs = workspaceDefinitionAt ws 2 l c
      case workspacePrepareRename ws 2 l c of
        Right (1, "inc", pos) -> do
          check ref "slice10-prepare-xmod" True
          check ref "slice10-prepare-range"
            ((1, fst pos, snd pos) `elem` defs)
        _other -> do
          check ref "slice10-prepare-xmod" False
          check ref "slice10-prepare-range" False
      -- Cross-module rename: every edit site spans the defining
      -- file and the importing file.
      case workspaceRename ws 2 l c "inc2" of
        Right sites -> do
          let files = sort (nub [f | (f, _sl, _sc) <- sites])
          check ref "positive-rename-xmod"
            (files == [1, 2] && not (null sites))
        Left _r -> check ref "positive-rename-xmod" False
      -- No-op rename agrees with the fresh-name plan: the edit
      -- sites never depend on the new spelling.
      check ref "positive-rename-noop"
        (workspaceRename ws 2 l c "inc" == workspaceRename ws 2 l c "inc2")
      -- Collision, reserved, operator and qualified (foreign)
      -- targets refuse with stable codes.
      check ref "negative-collision"
        (workspaceRename ws 2 l c "use" == Left RefCollision
         && renameRefusalCode RefCollision == "rename-collision")
      check ref "negative-reserved"
        (workspaceRename ws 2 l c "where" == Left RefReserved
         && workspaceRename ws 2 l c "" == Left RefReserved
         && renameRefusalCode RefReserved == "rename-reserved-name")
      check ref "negative-operator"
        (workspaceRename ws 2 l c "++" == Left RefReserved)
      check ref "negative-foreign"
        (workspaceRename ws 2 l c "Lib.inc2" == Left RefForeign
         && renameRefusalCode RefForeign == "rename-foreign-symbol")
      -- Boot-owned binders refuse under a caller-supplied boot set.
      check ref "negative-boot"
        (workspacePrepareRenameIn (Set.singleton "Lib") ws 2 l c
           == Left RefBoot
         && renameRefusalCode RefBoot == "rename-boot-symbol")
      -- Zero partial mutation: plans return no workspace, so
      -- repeated plans agree and navigation is unchanged.
      let defsBefore =
            [(f, dl, dc) | (pl, pc) <- probesIn 5 24
                         , (f, dl, dc) <- workspaceDefinitionAt ws 2 pl pc]
          refused = workspaceRename ws 2 l c "use"
          planned = workspaceRename ws 2 l c "inc2"
          defsAfter =
            [(f, dl, dc) | (pl, pc) <- probesIn 5 24
                         , (f, dl, dc) <- workspaceDefinitionAt ws 2 pl pc]
      check ref "negative-rename-no-mutation"
        (refused == Left RefCollision
         && planned == workspaceRename ws 2 l c "inc2"
         && defsBefore == defsAfter)

  -- Unknown files, invalid positions and dead positions refuse.
  check ref "negative-unknown-file"
    (workspacePrepareRename ws 9 1 1 == Left RefUnknownFile
     && workspaceRename ws 9 1 1 "x" == Left RefUnknownFile)
  check ref "negative-bad-pos"
    (workspacePrepareRename ws 2 0 1 == Left RefBadPosition
     && workspacePrepareRename ws 2 (-1) 3 == Left RefBadPosition
     && workspaceRename ws 2 1 (-1) "x" == Left RefBadPosition)
  check ref "negative-dead-pos"
    (workspacePrepareRename ws 2 99 1 == Left RefNoSymbol
     && workspaceRename ws 2 99 1 "x" == Left RefNoSymbol)

  -- Solo isolation: Solo's rename stays in file 3, and its name is
  -- a collision from App.
  case findRenameHit ws 3 3 of
    Nothing -> check ref "positive-rename-solo-isolation" False
    Just (l, c) -> case workspaceRename ws 3 l c "solo2" of
      Right sites ->
        check ref "positive-rename-solo-isolation"
          (sort (nub [f | (f, _sl, _sc) <- sites]) == [3])
      Left _r -> check ref "positive-rename-solo-isolation" False

  -- Token streams: full data for every home file, stable result
  -- id, and delta agreement on the current id.
  case (workspaceTokensFull ws 1, workspaceTokensFull ws 2) of
    (Just t1, Just t2) -> do
      check ref "positive-tokens-full"
        (not (null t1) && not (null t2))
      check ref "positive-tokens-resultid"
        ("\"resultId\":\"epoch-" `isInfixOf'` t1)
      check ref "positive-tokens-delta"
        (workspaceTokensDelta ws 1 Nothing == Just t1
         && workspaceTokensDelta ws 9 Nothing == Nothing)
      case extractRid t1 of
        Just rid -> check ref "positive-tokens-delta-agree"
          (workspaceTokensDelta ws 1 (Just rid) == Just "{\"edits\":[]}")
        Nothing -> check ref "positive-tokens-delta-agree" False
    _otherwise -> do
      check ref "positive-tokens-full" False
      check ref "positive-tokens-resultid" False
      check ref "positive-tokens-delta" False
      check ref "positive-tokens-delta-agree" False
  where
    isInfixOf' :: String -> String -> Bool
    isInfixOf' needle hay = any (needle `isPrefixOf'`) (tailsOf hay)
    isPrefixOf' :: String -> String -> Bool
    isPrefixOf' [] _ = True
    isPrefixOf' _ [] = False
    isPrefixOf' (x : xs) (y : ys) = x == y && isPrefixOf' xs ys
    tailsOf :: [a] -> [[a]]
    tailsOf [] = [[]]
    tailsOf s@(_ : rest) = s : tailsOf rest
    extractRid :: String -> Maybe String
    extractRid t =
      case [drop (length prefix) s
           | s <- tailsOf t, prefix `isPrefixOf'` s] of
        (rest : _) -> Just (takeWhile (/= '"') rest)
        [] -> Nothing
      where
        prefix = "\"resultId\":\""

-- | Direct 'SidecarShard.renameEditSites' pin over a single-file
-- server: every indexed span carrying the binder, sorted and
-- duplicate-free.
runShardPin :: Counter -> String -> [Decl] -> [(String, String)] -> IO ()
runShardPin ref src decls calls =
  let srv = newServerAt 1 src [] decls calls []
      sym = mkSym (docName (srvDoc srv)) "inc"
      sites = renameEditSites (srvIndex srv) sym
  in check ref "slice10-shard-sites"
       (not (null sites)
        && sites == nub (sort sites)
        && all (\(f, _s) -> f == 1) sites)

-- | Load the Lib/App sources through the real GHC parser into a
-- resident epoch for the MCP rename/token pins.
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
      check ref "positive-mcp-prepare" False
      check ref "positive-mcp-plan" False
      check ref "positive-mcp-plan-sites" False
      check ref "positive-mcp-tokens" False
    Just ep -> do
      let hits = concatMap (\(l, c) ->
                    case mcpPrepareRename ep libPath l c of
                      Right r -> [((l, c), r)]
                      Left _e -> [])
                (probesIn 6 40)
      case hits of
        (((l, c), (name, _sp)) : _rest) -> do
          checkEq ref "positive-mcp-prepare" "inc" name
          case mcpRenamePlan ep libPath l c "inc2" of
            Right plan -> do
              check ref "positive-mcp-plan" True
              check ref "positive-mcp-plan-sites"
                (sort (nub [n | (n, _s) <- mrpSites plan])
                 == ["inc", "use"])
            Left _e -> do
              check ref "positive-mcp-plan" False
              check ref "positive-mcp-plan-sites" False
          check ref "negative-mcp-reserved"
            (mcpRenamePlan ep libPath l c "where"
               == Left ("rename-reserved-name: reserved rename target: "
                        ++ "where")
             && mcpRenamePlan ep libPath l c "Lib.inc2"
               == Left ("rename-foreign-symbol: target outside home "
                        ++ "modules: Lib.inc2"))
          check ref "negative-mcp-collision"
            (mcpRenamePlan ep libPath l c "use"
               == Left ("rename-collision: rename target already bound: "
                        ++ "use"))
        [] -> do
          check ref "positive-mcp-prepare" False
          check ref "positive-mcp-plan" False
          check ref "positive-mcp-plan-sites" False
          check ref "negative-mcp-reserved" False
          check ref "negative-mcp-collision" False
      case mcpTokensFull ep libPath of
        Just t -> check ref "positive-mcp-tokens"
          (not (null t) && "\"data\":[" `isInfixOfT` t
           && "\"resultId\":\"epoch-" `isInfixOfT` t)
        Nothing -> check ref "positive-mcp-tokens" False
      check ref "negative-mcp-unknown-file"
        (mcpPrepareRename ep "Ghost.hs" 1 1
           == Left "rename-unknown-file: unknown file: Ghost.hs"
         && mcpTokensFull ep "Ghost.hs" == Nothing)
      check ref "negative-mcp-bad-pos"
        (mcpPrepareRename ep libPath 0 1
           == Left ("rename-bad-position: "
                    ++ "rename needs a positive line and non-negative col")
         && mcpPrepareRename ep libPath (-1) 2
           == Left ("rename-bad-position: "
                    ++ "rename needs a positive line and non-negative col"))
  where
    isInfixOfT :: String -> String -> Bool
    isInfixOfT needle hay =
      any (isPre needle) (tailsT hay)
      where
        isPre [] _ = True
        isPre _ [] = False
        isPre (x : xs) (y : ys) = x == y && isPre xs ys
    tailsT :: [a] -> [[a]]
    tailsT [] = [[]]
    tailsT s@(_ : rest) = s : tailsT rest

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
      check ref "slice10-real-extract" False
      hPutStrLn stderr ("  parse failed: " ++ show err)
    Right mods -> do
      let names = sort [Surf.modName m | m <- mods]
      checkEq ref "slice10-real-extract" ["App", "Lib", "Solo"] names
      let byName = Map.fromList [(Surf.modName m, lowerModule m)
                                | m <- mods]
      case (Map.lookup "Lib" byName, Map.lookup "App" byName,
            Map.lookup "Solo" byName) of
        (Just (libDs, libCs), Just (appDs, appCs),
         Just (soloDs, soloCs)) -> do
          checkEq ref "slice10-real-extract-lib" ["inc"]
            (sort [declName d | d <- libDs])
          checkEq ref "slice10-real-extract-app" ["use"]
            (sort [declName d | d <- appDs])
          checkEq ref "slice10-real-extract-solo" ["solo"]
            (sort [declName d | d <- soloDs])
          let ws = buildWs [(libSrc, libDs, libCs)
                           ,(appSrc, appDs, appCs)
                           ,(soloSrc, soloDs, soloCs)]
          runWorkspacePins ref ws
          runShardPin ref libSrc libDs libCs
        (_lib, _app, _solo) -> do
          check ref "slice10-real-extract-lib" False
          check ref "slice10-real-extract-app" False
          check ref "slice10-real-extract-solo" False

  -- Repair latency: 51 chained cross-module roundtrips over a
  -- 200-module workspace hold p50 < 2 ms / p99 < 8 ms.
  let bigWs = buildWs [chainTriple i | i <- [1 .. (200 :: Int)]]
  case findRenameHit bigWs 200 199 of
    Nothing -> check ref "slice10-repair-hit" False
    Just hit -> do
      check ref "slice10-repair-hit" True
      samples <- mapM (\_r -> benchRename bigWs 200 hit) [1 .. (51 :: Int)]
      let ordered = sort samples
      case (atIx ordered 25, atIx ordered 50) of
        (Just median, Just p99) -> do
          putStrLn ("info - slice10-query-ms-median=" ++ show median)
          putStrLn ("info - slice10-query-ms-p99=" ++ show p99)
          check ref "slice10-repair-p50" (median < 2.0)
          check ref "slice10-repair-p99" (p99 < 8.0)
        (Nothing, _p99) -> check ref "slice10-repair-samples" False
        (_median, Nothing) -> check ref "slice10-repair-samples" False

  -- MCP rename plan and tokens over a really parsed epoch.
  eStore <- loadMcpEpoch
  case eStore of
    Nothing -> do
      check ref "positive-mcp-prepare" False
      check ref "positive-mcp-plan" False
      check ref "positive-mcp-plan-sites" False
      check ref "positive-mcp-tokens" False
    Just (store, epHits) -> runMcpPins ref store epHits

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show passed ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
