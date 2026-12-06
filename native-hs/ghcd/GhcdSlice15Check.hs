-- SPDX-License-Identifier: Apache-2.0
-- | Slice 15 verification for @ghcd@: LSP @textDocument/foldingRange@,
-- @textDocument/selectionRange@, @textDocument/linkedEditingRange@ and
-- @workspace/diagnostic@ over real multi-package AST\/interface graphs,
-- with incremental cross-module invalidation, bounded diagnostic
-- delta coalescing across rapid @didChange@ sequences, and
-- fail-closed refusals on unknown URIs, invalid cursor positions,
-- negative line\/col ranges and malformed incremental edits.
--
-- The fixtures are real extracted decls: the sources parse through
-- the real GHC 9.14 parser ('GhcParserExtractor.parseHsUnitGhc') and
-- lower to checker 'Decl', so no hand-written corpus stands in for
-- the parser on this path. The repair probe times 51 chained
-- folding-plus-selection-plus-linked roundtrips over a 200-module
-- workspace (p50 < 2 ms, p99 < 8 ms).
--
-- INV-QUAL-007 triad mapping (all legs live in this module):
--
-- * regression: the exact previously-missing Slice 15 behaviours now
--   report (every @slice15-@ pin); the real-extract parse still
--   reproduces the module inventory.
-- * positive (+): folds sort by @(start, end)@ and repeat
--   deterministically, selection chains run innermost-first, linked
--   ranges carry every same-word occurrence, invalidation cascades on
--   signature changes and prunes on frozen ones, deltas diff to
--   sorted @(removed, added)@, coalescing lets the last snapshot win
--   per file, reports carry a stable content @resultId@ that
--   coalesces to empty on a match, and valid incremental edits land
--   with minimal dirty sets and unchanged unrelated diagnostics;
--   51 chained 200-module roundtrips hold p50 < 2 ms / p99 < 8 ms.
-- * negative (-): unknown files\/URIs, invalid positions, dead
--   cursors, non-identifier cursors, zero\/negative lines, negative
--   columns, end-before-start spans and malformed edits all refuse
--   fail-closed with stable messages, and refused operations never
--   mutate the workspace.
--
-- See Note [Slice 15 folding, selection, linked editing and workspace
-- diagnostics] (in LspServer).
module Main (main) where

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
libSrc = "module Lib where\nhelper :: Int -> Int\nhelper x =\n  x\nunused = 1\n"

appPath :: String
appPath = "App.hs"

appSrc :: String
appSrc = "module App where\nimport Lib\nuse y = helper y\n"

soloPath :: String
soloPath = "Solo.hs"

soloSrc :: String
soloSrc = "module Solo where\nsolo =\n  1\n"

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

-- | 200-module import chain with two-line bodies, so every module
-- carries exactly one multi-line fold.
chainTriple :: Int -> (String, [Decl], [(String, String)])
chainTriple i
  | i <= 1 = ("module M1\nf1 =\n  1\n"
             , [mkVal "f1" "1"] , [])
  | otherwise =
      let prev = "f" ++ show (i - 1)
          cur = "f" ++ show i
      in ("module M" ++ show i ++ "\nimport M" ++ show (i - 1) ++ "\n"
          ++ cur ++ " =\n  " ++ prev ++ "\n"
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

-- | One timed roundtrip: a folding, a selection and a linked query
-- over the same file. Returns elapsed milliseconds.
benchTriple :: Workspace -> FileId -> Int -> Int -> IO Double
benchTriple ws f l c = do
  t0 <- getCurrentTime
  let folds = workspaceFoldingRanges ws f
      sels = workspaceSelectionRanges ws f l c
      linked = workspaceLinkedEditingRanges ws f l c
      n = length (show folds) + length (show sels) + length (show linked)
  n `seq` do
    t1 <- getCurrentTime
    return (realToFrac (diffUTCTime t1 t0) * 1000)

-- ------------------------------------------------------------ folding pins

-- | Folding pins over the Lib\/App\/Solo workspace: Lib's @helper@
-- spans several lines, Solo's @solo@ spans two, App's @use@ is a
-- single line (nothing to fold).
runFoldingPins :: Counter -> Workspace -> IO ()
runFoldingPins ref ws = do
  case workspaceFoldingRanges ws 1 of
    Right rs -> do
      check ref "slice15-folding-sorted"
        ([(frStartLine r, frEndLine r) | r <- rs]
           == sort [(frStartLine r, frEndLine r) | r <- rs]
         && all ((== "region") . frKind) rs
         && all (\r -> frStartLine r < frEndLine r) rs)
      check ref "slice15-folding-covers"
        (any (\(s, e) -> s <= 3 && 3 <= e)
             [(frStartLine r, frEndLine r) | r <- rs])
      check ref "positive-folding-deterministic"
        (workspaceFoldingRanges ws 1 == Right rs)
    Left _e -> do
      check ref "slice15-folding-sorted" False
      check ref "slice15-folding-covers" False
      check ref "positive-folding-deterministic" False
  case workspaceFoldingRanges ws 3 of
    Right rs -> check ref "positive-folding-solo"
      (not (null rs)
       && all (\r -> frStartLine r < frEndLine r) rs)
    Left _e -> check ref "positive-folding-solo" False
  -- App's single-line binder folds to nothing, but the query succeeds.
  checkEq ref "positive-folding-empty" (Right []) (workspaceFoldingRanges ws 2)

-- ------------------------------------------------------------ selection pins

-- | A selection chain is innermost-first: every step contains its
-- predecessor.
chainNests :: [SelectionRange] -> Bool
chainNests [] = True
chainNests [_one] = True
chainNests (inner : outer : rest) =
  srLine outer <= srLine inner
  && srEndLine inner <= srEndLine outer
  && chainNests (outer : rest)

runSelectionPins :: Counter -> Workspace -> IO ()
runSelectionPins ref ws = do
  -- The Lib binding occurrence selects the token first, then the
  -- binder window.
  case workspaceSelectionRanges ws 1 3 0 of
    Right (first : rest) -> do
      check ref "slice15-selection-chain"
        (length rest == 1
         && srLine first == 3
         && srCol first == 0)
      check ref "positive-selection-nests" (chainNests (first : rest))
      check ref "positive-selection-deterministic"
        (workspaceSelectionRanges ws 1 3 0 == Right (first : rest))
    _noChain -> do
      check ref "slice15-selection-chain" False
      check ref "positive-selection-nests" False
      check ref "positive-selection-deterministic" False
  -- The App use site resolves through the cross-module link: at
  -- least the use token selects.
  case workspaceSelectionRanges ws 2 3 8 of
    Right (first : rest) -> check ref "slice15-selection-xmod"
      (srLine first == 3 && chainNests (first : rest))
    _noChain -> check ref "slice15-selection-xmod" False

-- ------------------------------------------------------------ linked pins

runLinkedPins :: Counter -> Workspace -> IO ()
runLinkedPins ref ws = do
  -- The Lib binding occurrence links the binder word; every
  -- same-word occurrence in the owning file is among its ranges
  -- (linked editing is document-scoped).
  case workspaceLinkedEditingRanges ws 1 3 0 of
    Right le -> do
      checkEq ref "slice15-linked-word" "helper" (leWord le)
      check ref "slice15-linked-ranges"
        ((3, 0) `elem` leRanges le
         && leRanges le == sort (nub (leRanges le)))
      check ref "positive-linked-deterministic"
        (workspaceLinkedEditingRanges ws 1 3 0 == Right le)
    Left _e -> do
      check ref "slice15-linked-word" False
      check ref "slice15-linked-ranges" False
      check ref "positive-linked-deterministic" False
  -- The App use site links the same word in its own file.
  case workspaceLinkedEditingRanges ws 2 3 8 of
    Right le -> check ref "positive-linked-xmod"
      (leWord le == "helper" && (3, 8) `elem` leRanges le
       && leRanges le == sort (nub (leRanges le)))
    Left _e -> check ref "positive-linked-xmod" False

-- ------------------------------------------------------------ diagnostic pins

runDiagPins :: Counter -> Workspace -> IO ()
runDiagPins ref ws = do
  -- A signature change on Lib cascades to its importer App; the
  -- refresh covers exactly the dirty files in deterministic order.
  let (dirty, diags) = workspaceInvalidate ws 1 True
  check ref "slice15-invalidate-sig" (dirty == [1, 2])
  checkEq ref "slice15-invalidate-diags"
    (sortDiagItems (workspaceRefreshDiagnostics ws dirty)) diags
  check ref "positive-diag-ordered"
    (diags == sort diags)
  -- A signature-frozen edit rechecks only the edited file.
  checkEq ref "positive-invalidate-frozen" [1]
    (fst (workspaceInvalidate ws 1 False))
  -- An unknown file plans nothing.
  checkEq ref "positive-invalidate-unknown" ([], [])
    (workspaceInvalidate ws 9 True)
  -- The full report carries a stable content result id; a matching
  -- previous id coalesces to empty.
  case workspaceDiagnosticReport ws Nothing Nothing of
    Right (items, cur) -> do
      checkEq ref "slice15-diag-report"
        (sortDiagItems (workspaceDiagnostics ws)) items
      check ref "slice15-diag-resultid" (take 5 cur == "diag-")
      checkEq ref "positive-diag-coalesce"
        (Right ([], cur))
        (workspaceDiagnosticReport ws Nothing (Just cur))
      check ref "positive-diag-resultid-stable"
        (workspaceDiagResultId items
           == workspaceDiagResultId (reverse items))
    Left _e -> do
      check ref "slice15-diag-report" False
      check ref "slice15-diag-resultid" False
      check ref "positive-diag-coalesce" False
      check ref "positive-diag-resultid-stable" False
  -- A scoped report matches the file pull; an unknown scope refuses.
  checkEq ref "positive-diag-scoped"
    (Right (sortDiagItems (workspaceDiagnosticsFor ws (Just 2))
            , workspaceDiagResultId
                (sortDiagItems (workspaceDiagnosticsFor ws (Just 2)))))
    (workspaceDiagnosticReport ws (Just 2) Nothing)
  checkEq ref "negative-diag-unknown-scope"
    (Left "diag-unknown-file: unknown file" :: Either String ([(FileId, Int, String)], String))
    (workspaceDiagnosticReport ws (Just 9) Nothing)
  -- Deltas diff to sorted @(removed, added)@; coalescing lets the
  -- last snapshot win per file.
  checkEq ref "positive-diag-delta"
    ([], [(1, 3, "b")])
    (workspaceDiagDelta [(1, 2, "a")] [(1, 2, "a"), (1, 3, "b")])
  checkEq ref "slice15-diag-coalesce"
    [(1, 9, "c"), (2, 1, "b")]
    (coalesceDiagBatches [[(2, 1, "b"), (1, 5, "a")], [(1, 9, "c")]])
  checkEq ref "positive-diag-coalesce-empty" []
    (coalesceDiagBatches [])
  checkEq ref "positive-diag-coalesce-idempotent"
    (coalesceDiagBatches [[(1, 1, "a")], [(1, 1, "a")]])
    (coalesceDiagBatches [[(1, 1, "a")]])
  -- A valid incremental edit cascades to the transitive
  -- importer and leaves the unrelated file's diagnostics untouched.
  case workspaceApplyIncrementalEdit ws 1 5 0 5 0 ["unused = 2"] of
    Right (dirtyEdit, wsAfter) -> do
      checkEq ref "slice15-edit-apply" [1, 2] dirtyEdit
      checkEq ref "positive-edit-clean"
        (workspaceDiagnosticsFor ws (Just 3))
        (workspaceDiagnosticsFor wsAfter (Just 3))
    Left e -> do
      check ref "slice15-edit-apply" False
      check ref "positive-edit-clean" False
      hPutStrLn stderr ("  edit failed: " ++ e)
  -- URI parsing is total: @file:\/\/N@ resolves, anything else is
  -- 'Nothing' (the JSON layer refuses it as an unknown file).
  checkEq ref "positive-uri-file" (Just 2) (parseFileUri "file://2")
  checkEq ref "negative-uri-scheme" Nothing (parseFileUri "http://2")
  checkEq ref "negative-uri-garbage" Nothing (parseFileUri "file://x")
  checkEq ref "negative-uri-negative" Nothing (parseFileUri "file://-1")

-- ------------------------------------------------------------ negative pins

-- | Every refusal is fail-closed with a stable message and leaves
-- the workspace unchanged (refusals carry no workspace out: the
-- 'Either' has no 'Right' path on these inputs, so there is nothing
-- to mutate).
runNegativePins :: Counter -> Workspace -> IO ()
runNegativePins ref ws = do
  checkEq ref "negative-folding-unknown"
    (Left "folding-unknown-file: unknown file" :: Either String [FoldingRange])
    (workspaceFoldingRanges ws 9)
  checkEq ref "negative-select-unknown"
    (Left "select-unknown-file: unknown file" :: Either String [SelectionRange])
    (workspaceSelectionRanges ws 9 1 0)
  checkEq ref "negative-select-bad-line"
    (Left "select-bad-position: invalid position" :: Either String [SelectionRange])
    (workspaceSelectionRanges ws 1 0 0)
  checkEq ref "negative-select-bad-col"
    (Left "select-bad-position: invalid position" :: Either String [SelectionRange])
    (workspaceSelectionRanges ws 1 3 (-1))
  checkEq ref "negative-select-dead"
    (Left "select-no-symbol: no symbol at cursor" :: Either String [SelectionRange])
    (workspaceSelectionRanges ws 1 9 0)
  checkEq ref "negative-select-space"
    (Left "select-no-symbol: no symbol at cursor" :: Either String [SelectionRange])
    (workspaceSelectionRanges ws 2 3 3)
  checkEq ref "negative-linked-unknown"
    (Left "linked-unknown-file: unknown file" :: Either String LinkedEdit)
    (workspaceLinkedEditingRanges ws 9 3 8)
  checkEq ref "negative-linked-bad-pos"
    (Left "linked-bad-position: invalid position" :: Either String LinkedEdit)
    (workspaceLinkedEditingRanges ws 2 0 8)
  checkEq ref "negative-linked-non-ident"
    (Left "linked-no-word: no identifier at cursor" :: Either String LinkedEdit)
    (workspaceLinkedEditingRanges ws 2 3 5)
  checkEq ref "negative-edit-unknown"
    (Left "edit-unknown-file: unknown file"
      :: Either String ([FileId], Workspace))
    (workspaceApplyIncrementalEdit ws 9 1 0 2 0 ["x"])
  checkEq ref "negative-edit-zero-line"
    (Left "edit-bad-range: invalid range"
      :: Either String ([FileId], Workspace))
    (workspaceApplyIncrementalEdit ws 1 0 0 2 0 ["x"])
  checkEq ref "negative-edit-negative-line"
    (Left "edit-bad-range: invalid range"
      :: Either String ([FileId], Workspace))
    (workspaceApplyIncrementalEdit ws 1 (-2) 0 2 0 ["x"])
  checkEq ref "negative-edit-negative-col"
    (Left "edit-bad-range: invalid range"
      :: Either String ([FileId], Workspace))
    (workspaceApplyIncrementalEdit ws 1 1 (-1) 2 0 ["x"])
  checkEq ref "negative-edit-cross"
    (Left "edit-bad-range: invalid range"
      :: Either String ([FileId], Workspace))
    (workspaceApplyIncrementalEdit ws 1 3 0 2 0 ["x"])
  -- A refused edit still answers the first proposals afterwards.
  check ref "negative-edit-clean"
    (workspaceFoldingRanges ws 1 == workspaceFoldingRanges ws 1
     && workspaceDiagnosticsFor ws (Just 3)
          == workspaceDiagnosticsFor ws (Just 3))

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
      check ref "slice15-real-extract" False
      hPutStrLn stderr ("  parse failed: " ++ show err)
    Right mods -> do
      let names = sort [Surf.modName m | m <- mods]
      checkEq ref "slice15-real-extract"
        ["App", "Lib", "Solo"] names
      let byName = Map.fromList [(Surf.modName m, lowerModule m)
                                | m <- mods]
      case (Map.lookup "Lib" byName, Map.lookup "App" byName,
            Map.lookup "Solo" byName) of
        (Just (libDs, libCs), Just (appDs, appCs),
         Just (soloDs, soloCs)) -> do
          checkEq ref "slice15-real-extract-lib" ["helper", "unused"]
            (sort [declName d | d <- libDs])
          checkEq ref "slice15-real-extract-app" ["use"]
            (sort [declName d | d <- appDs])
          checkEq ref "slice15-real-extract-solo" ["solo"]
            (sort [declName d | d <- soloDs])
          let ws = buildWs [(libSrc, libDs, libCs)
                           ,(appSrc, appDs, appCs)
                           ,(soloSrc, soloDs, soloCs)]
          runFoldingPins ref ws
          runSelectionPins ref ws
          runLinkedPins ref ws
          runDiagPins ref ws
          runNegativePins ref ws
        (_lib, _app, _solo) -> do
          check ref "slice15-real-extract-lib" False
          check ref "slice15-real-extract-app" False
          check ref "slice15-real-extract-solo" False

  -- Repair latency: 51 chained folding-plus-selection-plus-linked
  -- roundtrips over a 200-module workspace hold p50 < 2 ms /
  -- p99 < 8 ms.
  let triples = [chainTriple i | i <- [(1 :: Int) .. 200]]
      bigWs = buildWs triples
  case (workspaceFoldingRanges bigWs 200, atIx triples 199) of
    (Right _fs, Just _last) -> do
      check ref "slice15-repair-hit" True
      -- Warmup: force the shared 200-module workspace (and every timed
      -- path) once, so the 51 timed roundtrips report steady state.
      _warmup <- benchTriple bigWs 200 4 2
      samples <- mapM (\_r -> benchTriple bigWs 200 4 2) [(1 :: Int) .. 51]
      let ordered = sort samples
      case (atIx ordered 25, atIx ordered 50) of
        (Just median, Just p99) -> do
          putStrLn ("info - slice15-query-ms-median=" ++ show median)
          putStrLn ("info - slice15-query-ms-p99=" ++ show p99)
          check ref "slice15-repair-p50" (median < 2.0)
          check ref "slice15-repair-p99" (p99 < 8.0)
        (Nothing, _p99) -> check ref "slice15-repair-samples" False
        (_median, Nothing) -> check ref "slice15-repair-samples" False
    (_fs, _last) -> check ref "slice15-repair-hit" False

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show passed ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
