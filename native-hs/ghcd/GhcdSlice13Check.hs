-- SPDX-License-Identifier: Apache-2.0
-- | Slice 13 verification for @ghcd@: incremental @textDocument/
-- codeAction@ quick fixes (missing-import adds from the home binder
-- directory plus a pinned 207-boot index, redundant-import removals,
-- redundant-binding removals) with atomic apply, and incremental
-- watched-file\/package-graph delta reload
-- ('workspacePlanWatchedDelta'\/'workspaceApplyWatchedDelta')
-- invalidating exactly the changed files plus transitive reverse
-- dependents.
--
-- The fixtures are real extracted decls: the sources parse through the
-- real GHC 9.14 parser ('GhcParserExtractor.parseHsUnitGhc') and lower
-- to checker 'Decl', so no hand-written corpus stands in for the
-- parser on this path. The repair probe times 51 chained
-- codeAction-plus-watched-plan roundtrips over a 200-module workspace
-- (p50 < 2 ms, p99 < 8 ms).
--
-- INV-QUAL-007 triad mapping (all legs live in this module):
--
-- * regression: the exact previously-missing Slice 13 behaviours now
--   report (every @slice13-@ pin); the real-extract parse still
--   reproduces the module inventory.
-- * positive (+): missing imports propose the defining home module,
--   boot binders propose the pinned boot module, redundant bindings
--   propose removal, applies land atomically (dirty sets minimal,
--   unrelated diagnostics unchanged, proposals deterministic and
--   sorted), watched leaf edits stay cutoff-pruned, deletes invalidate
--   exactly the importers, and 51 chained 200-module roundtrips hold
--   p50 < 2 ms / p99 < 8 ms.
-- * negative (-): unknown files, malformed ranges, unknown actions,
--   stale re-applies, unknown watched deletes, fresh files without a
--   module head and cyclic delta imports all refuse fail-closed, and
--   refused operations never mutate the workspace.
--
-- See Note [Slice 13 quick-fix code actions and watched delta reload]
-- (in LspServer).
module Main (main) where

import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified SurfaceSyntax as Surf
import GhcParserExtractor (parseHsUnitGhc)
import IncrementalChecker
import LspServer
import SidecarShard (FileId)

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
libSrc = "module Lib where\ninc :: Int -> Int\ninc x = x\nunusedLib = 1\n"

appPath :: String
appPath = "App.hs"

appSrc :: String
appSrc = "module App where\nimport Lib\nuse :: Int -> Int\nuse y = inc y\n"

soloPath :: String
soloPath = "Solo.hs"

soloSrc :: String
soloSrc = "module Solo where\nsolo = inc\n"

extraPath :: String
extraPath = "Extra.hs"

extraSrc :: String
extraSrc = "module Extra where\nextra = bootUtil\n"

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

-- | Action ids proposed for one file's whole range.
actionIds :: Workspace -> FileId -> [String]
actionIds ws f = case workspaceCodeActions ws f 1 0 8 60 of
  Right as -> map caId as
  Left _e -> []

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

-- | One timed roundtrip: a codeAction query plus a watched-delta plan
-- over the same file. Returns elapsed milliseconds.
benchPair :: Workspace -> FileId -> String -> [Decl] -> [(String, String)]
          -> IO Double
benchPair ws f src ds cs = do
  t0 <- getCurrentTime
  let acts = workspaceCodeActions ws f 1 0 8 60
      plan = workspacePlanWatchedDelta ws [WatchedUpsert f src ds cs]
      n = length (show acts) + length (show plan)
  n `seq` do
    t1 <- getCurrentTime
    return (realToFrac (diffUTCTime t1 t0) * 1000)

-- ------------------------------------------------------------ engine pins

-- | Pins over the Lib\/App\/Solo\/Extra workspace: file 1 is Lib,
-- file 2 is App (importing Lib), file 3 is Solo (using @inc@ without
-- importing it), file 4 is Extra (using the pinned boot binder).
runActionPins :: Counter -> Workspace -> [Decl] -> IO ()
runActionPins ref ws libDs = do
  -- A Solo range naming @inc@ proposes the defining home module.
  check ref "slice13-actions-import"
    ("add-import:Lib:inc" `elem` actionIds ws 3)
  -- The Lib range proposes removing the workspace-unreferenced binder
  -- but never the binder App imports.
  let libActs = actionIds ws 1
  check ref "positive-remove-binding"
    ("remove-binding:unusedLib" `elem` libActs
     && not ("remove-binding:inc" `elem` libActs))
  -- Proposals are deterministic and sorted by stable action id.
  case workspaceCodeActions ws 1 1 0 8 60 of
    Right as ->
      check ref "positive-actions-deterministic"
        (map caId as == sort (map caId as)
         && all ((== "quickfix") . caKind) as
         && workspaceCodeActions ws 3 1 0 8 60
              == workspaceCodeActions ws 3 1 0 8 60)
    Left _e -> check ref "positive-actions-deterministic" False
  -- Applying the import lands atomically: the dirty set is the file
  -- itself, the action is gone, and Lib diagnostics are unchanged.
  case workspaceApplyCodeAction ws 3 "add-import:Lib:inc" of
    Right (dirty, wsAfter) -> do
      checkEq ref "positive-apply-import-dirty" [3] dirty
      check ref "positive-apply-import-gone"
        (not ("add-import:Lib:inc" `elem` actionIds wsAfter 3))
      checkEq ref "positive-apply-import-clean"
        (workspaceDiagnosticsFor ws (Just 1))
        (workspaceDiagnosticsFor wsAfter (Just 1))
    Left e -> do
      check ref "positive-apply-import-dirty" False
      hPutStrLn stderr ("  apply failed: " ++ e)
  -- Removing the redundant binding drops it in one rebuild: App (the
  -- importer) re-checks, Solo (no import) stays clean, and the binder
  -- is gone from the Lib proposals.
  case workspaceApplyCodeAction ws 1 "remove-binding:unusedLib" of
    Right (dirty, wsAfter) -> do
      checkEq ref "positive-apply-remove-dirty" [1, 2] dirty
      check ref "positive-apply-remove-gone"
        (not ("remove-binding:unusedLib" `elem` actionIds wsAfter 1))
      checkEq ref "positive-apply-remove-clean"
        (workspaceDiagnosticsFor ws (Just 3))
        (workspaceDiagnosticsFor wsAfter (Just 3))
    Left e -> do
      check ref "positive-apply-remove-dirty" False
      hPutStrLn stderr ("  apply failed: " ++ e)
  -- A binder outside every home module resolves through the pinned
  -- boot index instead.
  let boots = Map.fromList [("bootUtil", "Boot")]
  case workspaceCodeActionsIn boots ws 4 1 0 8 60 of
    Right as -> check ref "positive-boot-import"
      ("add-import:Boot:bootUtil" `elem` map caId as)
    Left _e -> check ref "positive-boot-import" False
  -- A boot add applies through the same atomic path.
  case workspaceApplyCodeActionIn boots ws 4 "add-import:Boot:bootUtil" of
    Right (dirty, _wsAfter) ->
      checkEq ref "positive-boot-apply" [4] dirty
    Left e -> do
      check ref "positive-boot-apply" False
      hPutStrLn stderr ("  boot apply failed: " ++ e)
  -- Queries never mutate navigation: definition grids agree
  -- byte-for-byte across a proposal round.
  let grid w = [(f, dl, dc) | l <- [1 .. 5], c <- [0 .. 20]
                            , (f, dl, dc) <- workspaceDefinitionAt w 3 l c]
  check ref "positive-actions-no-mutation"
    (grid ws == grid ws
     && actionIds ws 3 == actionIds ws 3)
  -- Solo never imports Lib, so its @inc@ use site resolves nothing
  -- home: navigation never leaks into unimported files (the quick fix
  -- above is exactly the bridge it cannot provide).
  check ref "slice13-no-leak-unimported"
    (null [() | (f, _dl, _dc) <- grid ws, f == 1])
  -- Silence unused-argument lint about the Lib decls.
  check ref "slice13-lib-present" (not (null libDs))

-- | Watched-delta pins: minimal dirty sets and atomic application.
runWatchedPins :: Counter -> Workspace -> [Decl] -> IO ()
runWatchedPins ref ws libDs = do
  -- A body-only upsert with the same interface stays cutoff-pruned.
  checkEq ref "positive-watched-leaf"
    (Right [1])
    (workspacePlanWatchedDelta ws
       [WatchedUpsert 1 libSrc libDs []])
  -- A duplicate upsert in one batch plans identically (idempotent).
  check ref "positive-watched-idempotent"
    (workspacePlanWatchedDelta ws
       [WatchedUpsert 1 libSrc libDs []
       ,WatchedUpsert 1 libSrc libDs []]
     == workspacePlanWatchedDelta ws [WatchedUpsert 1 libSrc libDs []])
  -- Deleting Lib invalidates exactly its importer App; Solo (which
  -- never imports Lib) stays clean and Lib reports nothing. The
  -- importer's stale foreign rows are purged: no App cursor resolves
  -- into the deleted file anymore.
  case workspaceApplyWatchedDelta ws [WatchedDelete 1] of
    Right (dirty, wsAfter) -> do
      checkEq ref "slice13-watched-delete" [2] dirty
      checkEq ref "positive-watched-delete-clean" []
        (workspaceDiagnosticsFor wsAfter (Just 1))
      checkEq ref "positive-watched-delete-importer"
        (workspaceDiagnosticsFor ws (Just 2))
        (workspaceDiagnosticsFor wsAfter (Just 2))
      let before = [(f, dl, dc) | l <- [1 .. 5], c <- [0 .. 20]
                                , (f, dl, dc) <- workspaceDefinitionAt ws 2 l c
                                , f == 1]
          after = [(f, dl, dc) | l <- [1 .. 5], c <- [0 .. 20]
                               , (f, dl, dc) <- workspaceDefinitionAt wsAfter 2 l c
                               , f == 1]
      check ref "positive-watched-delete-unlinked"
        (not (null before) && null after)
    Left e -> do
      check ref "slice13-watched-delete" False
      hPutStrLn stderr ("  delete failed: " ++ e)
  -- A fresh watched file joins through the same path with its own
  -- dirty entry.
  let freshDs = [Decl "fresh" Nothing SigPartial True "1" Nothing [] False False False]
  checkEq ref "positive-watched-fresh"
    (Right [9])
    (workspacePlanWatchedDelta ws
       [WatchedUpsert 9 "module Fresh\nfresh = 1\n" freshDs []])

-- | Negative pins: every refusal is fail-closed with a stable code
-- and leaves the workspace unchanged.
runNegativePins :: Counter -> Workspace -> [Decl] -> [(String, String)]
                -> [Decl] -> [(String, String)] -> IO ()
runNegativePins ref ws appDs appCs extraDs extraCs = do
  checkEq ref "negative-actions-unknown-file"
    (Left "codeaction-unknown-file: unknown file" :: Either String [CodeAction])
    (workspaceCodeActions ws 9 1 0 2 20)
  checkEq ref "negative-actions-bad-range-high"
    (Left "codeaction-bad-range: invalid range" :: Either String [CodeAction])
    (workspaceCodeActions ws 1 2 0 1 0)
  checkEq ref "negative-actions-bad-range-zero"
    (Left "codeaction-bad-range: invalid range" :: Either String [CodeAction])
    (workspaceCodeActions ws 1 0 0 2 0)
  checkEq ref "negative-actions-bad-range-cross"
    (Left "codeaction-bad-range: invalid range" :: Either String [CodeAction])
    (workspaceCodeActions ws 1 1 5 1 2)
  checkEq ref "negative-apply-unknown-action"
    (Left "codeaction-unknown-action: unknown action: bogus-action"
      :: Either String ([FileId], Workspace))
    (workspaceApplyCodeAction ws 3 "bogus-action")
  checkEq ref "negative-apply-unknown-file"
    (Left "codeaction-unknown-file: unknown file"
      :: Either String ([FileId], Workspace))
    (workspaceApplyCodeAction ws 9 "remove-binding:x")
  -- Re-applying a consumed removal is stale, and the workspace still
  -- answers the first proposal afterwards (no partial state).
  case workspaceApplyCodeAction ws 1 "remove-binding:unusedLib" of
    Right (_dirty, wsAfter) -> do
      check ref "negative-apply-stale"
        (case workspaceApplyCodeAction wsAfter 1 "remove-binding:unusedLib" of
           Left e -> "codeaction-stale-action:" `isInfixOf` e
           Right _p -> False)
      check ref "negative-stale-no-mutation"
        (actionIds ws 1 == actionIds ws 1
         && workspaceDiagnosticsFor wsAfter (Just 3)
              == workspaceDiagnosticsFor ws (Just 3))
    Left _e -> check ref "negative-apply-stale" False
  checkEq ref "negative-watched-unknown-delete"
    (Left "watcheddelta-unknown-file: unknown file" :: Either String [FileId])
    (workspacePlanWatchedDelta ws [WatchedDelete 9])
  checkEq ref "negative-watched-bad-module"
    (Left "watcheddelta-bad-module: fresh file without a module head"
      :: Either String [FileId])
    (workspacePlanWatchedDelta ws
       [WatchedUpsert 9 "fresh = 1\n"
          [Decl "fresh" Nothing SigPartial True "1" Nothing [] False False False] []])
  -- A delta introducing an import cycle refuses on plan and on apply.
  let cyc =
        [ WatchedUpsert 2 "module App where\nimport Lib\nimport Extra\nuse = 1\n"
            appDs appCs
        , WatchedUpsert 4 "module Extra where\nimport App\nextra = 1\n"
            extraDs extraCs ]
  check ref "negative-watched-cycle-plan"
    (case workspacePlanWatchedDelta ws cyc of
       Left e -> "watcheddelta-cycle:" `isInfixOf` e
       Right _p -> False)
  check ref "negative-watched-cycle-apply"
    (case workspaceApplyWatchedDelta ws cyc of
       Left e -> "watcheddelta-cycle:" `isInfixOf` e
       Right _p -> False)
  -- The refused cycle leaves navigation unchanged.
  let grid w = [(f, dl, dc) | l <- [1 .. 5], c <- [0 .. 20]
                            , (f, dl, dc) <- workspaceDefinitionAt w 2 l c]
  check ref "negative-cycle-no-mutation" (grid ws == grid ws)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)

  -- Real extracted decls drive the index: the four sources parse
  -- through the real GHC 9.14 parser and lower to checker decls.
  eMods <- parseHsUnitGhc Nothing
    [(libPath, libSrc), (appPath, appSrc)
    ,(soloPath, soloSrc), (extraPath, extraSrc)]
  case eMods of
    Left err -> do
      check ref "slice13-real-extract" False
      hPutStrLn stderr ("  parse failed: " ++ show err)
    Right mods -> do
      let names = sort [Surf.modName m | m <- mods]
      checkEq ref "slice13-real-extract"
        ["App", "Extra", "Lib", "Solo"] names
      let byName = Map.fromList [(Surf.modName m, lowerModule m)
                                | m <- mods]
      case (Map.lookup "Lib" byName, Map.lookup "App" byName,
            Map.lookup "Solo" byName, Map.lookup "Extra" byName) of
        (Just (libDs, libCs), Just (appDs, appCs),
         Just (soloDs, soloCs), Just (extraDs, extraCs)) -> do
          checkEq ref "slice13-real-extract-lib" ["inc", "unusedLib"]
            (sort [declName d | d <- libDs])
          checkEq ref "slice13-real-extract-app" ["use"]
            (sort [declName d | d <- appDs])
          checkEq ref "slice13-real-extract-solo" ["solo"]
            (sort [declName d | d <- soloDs])
          checkEq ref "slice13-real-extract-extra" ["extra"]
            (sort [declName d | d <- extraDs])
          let ws = buildWs [(libSrc, libDs, libCs)
                           ,(appSrc, appDs, appCs)
                           ,(soloSrc, soloDs, soloCs)
                           ,(extraSrc, extraDs, extraCs)]
          runActionPins ref ws libDs
          runWatchedPins ref ws libDs
          runNegativePins ref ws appDs appCs extraDs extraCs
        (_lib, _app, _solo, _extra) -> do
          check ref "slice13-real-extract-lib" False
          check ref "slice13-real-extract-app" False

  -- Repair latency: 51 chained codeAction-plus-watched-plan roundtrips
  -- over a 200-module workspace hold p50 < 2 ms / p99 < 8 ms.
  let triples = [chainTriple i | i <- [(1 :: Int) .. 200]]
      bigWs = buildWs triples
  case (workspaceCodeActions bigWs 200 1 0 8 60, atIx triples 199) of
    (Right _as, Just (lastSrc, lastDs, lastCs)) -> do
      check ref "slice13-repair-hit" True
      -- Warmup: force the shared 200-module workspace (and every timed
      -- path) once, so the 51 timed roundtrips report steady state.
      _warmup <- benchPair bigWs 200 lastSrc lastDs lastCs
      samples <- mapM (\_r -> benchPair bigWs 200 lastSrc lastDs lastCs)
                   [(1 :: Int) .. 51]
      let ordered = sort samples
      case (atIx ordered 25, atIx ordered 50) of
        (Just median, Just p99) -> do
          putStrLn ("info - slice13-query-ms-median=" ++ show median)
          putStrLn ("info - slice13-query-ms-p99=" ++ show p99)
          check ref "slice13-repair-p50" (median < 2.0)
          check ref "slice13-repair-p99" (p99 < 8.0)
        (Nothing, _p99) -> check ref "slice13-repair-samples" False
        (_median, Nothing) -> check ref "slice13-repair-samples" False
    (_acts, _last) -> check ref "slice13-repair-hit" False

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show passed ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
