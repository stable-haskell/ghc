-- SPDX-License-Identifier: Apache-2.0
-- | Slice 9 verification for @ghcd@: transitive reverse-dependency and
-- interface-ABI invalidation across multi-module workspaces backed by
-- real 207-boot-module interfaces, plus the live diagnostics refresh
-- and the Slice-9 latency budget.
--
-- The home fixtures parse through the real GHC 9.14 parser
-- ('GhcParserExtractor.parseHsUnitGhc') and lower to checker 'Decl's,
-- so no hand-written corpus stands in for the parser. The boot
-- interface half loads the real @.build\/boot-archive@ digests
-- ('GhcdSlice9.loadBootInterfaces'): exactly 207 modules, every
-- interface hash a 32-hex digest, and the home closure over a real
-- boot import pins the boot module while planning only home modules.
-- The triad core pins cutoff vs cascading invalidation
-- ('workspacePlanEdit' prunes body-only\/comment-only edits to the
-- edited file via ABI fingerprint equality and cascades exported
-- signature edits through every transitive importer, with
-- 'GhcdMcpTools.mcpAbiDirty' agreeing), and the negative legs pin
-- fail-closed behavior (cyclic imports, corrupt shard summaries,
-- stale diagnostics, unknown modules). The repair probe times 51
-- chained 200-module ABI invalidation plans (p50 < 2 ms, p99 < 8 ms).
--
-- See Note [Slice 9 transitive ABI invalidation] (in
-- IncrementalChecker and LspServer) and Note [Slice 9 boot-backed
-- invalidation] (in GhcdSlice9).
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
import GhcdSlice9
import SidecarShard
import GhcdMcpTools (mcpAbiDirty)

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

bootArchiveRoot :: String
bootArchiveRoot = ".build/boot-archive"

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

-- | Find a binder's declaration by name (total: 'Nothing' when absent).
findDecl :: [Decl] -> String -> Maybe Decl
findDecl ds n = case filter (\d -> declName d == n) ds of
  (d : _rest) -> Just d
  [] -> Nothing

-- | Replace one binder's signature, keeping its body.
resigDecl :: [Decl] -> String -> String -> [Decl]
resigDecl ds n sig = case findDecl ds n of
  Nothing -> ds
  Just d -> map (\x -> if declName x == n then d { declSig = Just sig } else x) ds

-- | Replace one binder's body, keeping its signature.
rebodyDecl :: [Decl] -> String -> String -> [Decl]
rebodyDecl ds n body = case findDecl ds n of
  Nothing -> ds
  Just d -> map (\x -> if declName x == n then d { declBody = body } else x) ds

-- | Flip one binder's body to a comment-only variant of itself.
commentify :: String -> String
commentify body = "-- touched\n" ++ body

-- | One timed ABI invalidation plan: fingerprint-gated dirty set over
-- the chain. Returns elapsed milliseconds.
benchPlan :: ModGraph -> Map.Map String HSig -> Map.Map String HSig
          -> String -> IO Double
benchPlan g oldAbi newAbi root = do
  t0 <- getCurrentTime
  let dirty = planAbiInvalidation g oldAbi newAbi root
      n = length dirty
  n `seq` do
    t1 <- getCurrentTime
    return (realToFrac (diffUTCTime t1 t0) * 1000)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)

  -- Regression leg: the real boot archive backs invalidation.
  eIfaces <- loadBootInterfaces bootArchiveRoot
  bootName <- case eIfaces of
    Left err -> do
      check ref "slice9-boot-207" False
      hPutStrLn stderr ("  boot load failed: " ++ err)
      return ""
    Right ifaces -> do
      checkEq ref "slice9-boot-207" 207 (length ifaces)
      check ref "slice9-boot-hashes"
        (not (null ifaces)
         && all (\i -> length (biHash i) == 32
                      && all isHexChar (biHash i)) ifaces)
      check ref "slice9-boot-names"
        (sort (bootModuleNames ifaces) == bootModuleNames ifaces
         && length (nub (bootModuleNames ifaces)) == length ifaces)
      let base = case filter (\i -> biModule i == "GHC.Internal.Base") ifaces of
            (b : _rest) -> b
            [] -> headOr ifaces
      check ref "slice9-boot-base"
        (not (null (biImports base)) && all (all isHexChar . snd) (biImports base))
      return (biModule base)

  -- Real extracted decls drive the index: Lib imports a real boot
  -- module, App imports Lib, Solo stands alone.
  let libPath = "Lib.hs"
      appPath = "App.hs"
      libSrc = "module Lib where\nimport " ++ bootName
               ++ "\ninc :: Int -> Int\ninc x = x\n"
      appSrc = "module App where\nimport Lib\nuse :: Int -> Int\nuse y = inc y\n"
  eMods <- parseHsUnitGhc Nothing
    [(libPath, libSrc), (appPath, appSrc), (soloPath, soloSrc)]
  case eMods of
    Left err -> do
      check ref "slice9-real-extract" False
      hPutStrLn stderr ("  parse failed: " ++ show err)
    Right mods -> do
      let names = sort [Surf.modName m | m <- mods]
      checkEq ref "slice9-real-extract" ["App", "Lib", "Solo"] names
      let byName = Map.fromList [(Surf.modName m, lowerModule m)
                                | m <- mods]
      case (Map.lookup "Lib" byName, Map.lookup "App" byName,
            Map.lookup "Solo" byName) of
        (Just (libDs, libCs), Just (appDs, appCs),
         Just (soloDs, soloCs)) -> do
          checkEq ref "slice9-real-extract-lib" ["inc"]
            (sort [declName d | d <- libDs])
          checkEq ref "slice9-real-extract-app" ["use"]
            (sort [declName d | d <- appDs])
          checkEq ref "slice9-real-extract-solo" ["solo"]
            (sort [declName d | d <- soloDs])
          let ws = buildWs [(libSrc, libDs, libCs)
                           , (appSrc, appDs, appCs)
                           , (soloSrc, soloDs, soloCs)]
              bootPairs = case eIfaces of
                Right ifaces -> Just ifaces
                Left _e -> Nothing
              mLibInc = findDecl libDs "inc"
          -- 207-boot closure resolution: App's transitive closure
          -- covers home App+Lib and pins exactly the boot import.
          case bootPairs of
            Nothing -> check ref "slice9-boot-closure" False
            Just ifaces -> case resolveClosure
                  [("Lib", [bootName]), ("App", ["Lib"]), ("Solo", [])]
                  ifaces "App" of
              Left err2 -> do
                check ref "slice9-boot-closure" False
                hPutStrLn stderr ("  closure failed: " ++ err2)
              Right (home, pinned) -> do
                checkEq ref "slice9-boot-closure-home" ["App", "Lib"] home
                checkEq ref "slice9-boot-closure-pinned" [bootName] pinned

          -- Positive (+): body-only and comment-only edits stay
          -- cutoff-pruned; the ABI fingerprint agrees.
          case mLibInc of
            Nothing -> check ref "slice9-cutoff-prune" False
            Just libInc -> do
              let bodyOnly = rebodyDecl libDs "inc"
                    (declBody libInc ++ " ")
                  commentOnly = rebodyDecl libDs "inc"
                    (commentify (declBody libInc))
                  (dirtyBody, changedBody) =
                    workspacePlanEdit ws 1 bodyOnly
                  (dirtyComment, changedComment) =
                    workspacePlanEdit ws 1 commentOnly
              checkEq ref "slice9-cutoff-prune" ([1], False)
                (dirtyBody, changedBody)
              checkEq ref "slice9-cutoff-comment" ([1], False)
                (dirtyComment, changedComment)
              let (_dBody, wsBody) =
                    workspaceApplyDeclEdit ws 1 libSrc bodyOnly libCs
              check ref "slice9-abi-stable"
                (workspaceAbi wsBody 1 == workspaceAbi ws 1
                 && workspaceAbi ws 9 == Nothing)

              -- Positive (+): an exported signature edit cascades
              -- through every transitive importer and agrees with the
              -- MCP plan.
              let sigChanged = resigDecl libDs "inc" "Int -> Bool"
                  (dirtySig, changedSig) = workspacePlanEdit ws 1 sigChanged
                  modHex ds = hsigHex (abiFingerprint
                    [(declName d, declSig d, True) | d <- ds])
                  oldHex = [("Lib", modHex libDs), ("App", modHex appDs)]
                  newHex = [("Lib", modHex sigChanged)
                           , ("App", modHex appDs)]
                  mcpCascade = mcpAbiDirty [("Lib", [bootName])
                                          , ("App", ["Lib"])
                                          , ("Solo", [])]
                    oldHex newHex "Lib"
              checkEq ref "slice9-cascade-sig" ([1, 2], True)
                (dirtySig, changedSig)
              checkEq ref "slice9-mcp-abi" ["Lib", "App"] mcpCascade
              checkEq ref "slice9-mcp-cutoff" ["Lib"]
                (mcpAbiDirty [("Lib", [bootName]), ("App", ["Lib"])]
                  oldHex oldHex "Lib")

              -- Positive (+): Solo is never in any dirty set, and the
              -- applied edit rebuilds routing plus refreshes diagnostics.
              check ref "positive-solo-untouched"
                (not (3 `elem` dirtyBody) && not (3 `elem` dirtySig))
              let (appliedDirty, appliedWs) =
                    workspaceApplyDeclEdit ws 1 libSrc bodyOnly libCs
              checkEq ref "positive-apply-dirty" [1] appliedDirty
              check ref "positive-apply-routing"
                (not (null [(f, dl, dc)
                           | (l, c) <- [(l2, c2) | l2 <- [1 .. 8]
                                                     , c2 <- [0 .. 48]]
                           , (f, dl, dc) <- workspaceDefinitionAt appliedWs 2 l c
                           , f == 1]))
              checkEq ref "positive-apply-refresh"
                (workspaceDiagnosticsFor appliedWs (Just 1))
                (workspaceRefreshDiagnostics appliedWs appliedDirty)

              -- Negative (-): cyclic imports fail closed.
              check ref "negative-cyclic"
                (detectCycle [("A", ["B"]), ("B", ["A"])] /= Nothing
                 && detectCycle [("A", ["B"]), ("B", [])] == Nothing)
              case bootPairs of
                Nothing -> check ref "negative-cyclic-closure" False
                Just ifaces -> check ref "negative-cyclic-closure"
                  (case resolveClosure [("A", ["B"]), ("B", ["A"])]
                          ifaces "A" of
                     Left _e -> True
                     Right _ok -> False)

              -- Negative (-): corrupt shard summaries fail closed; real
              -- shards validate.
              let sym = SymId (UnitIdHash 1) (ModSymIdx 1)
                          (NameSpaceTag 1) (OccStrIdx 1)
                  sp = SourceSpan 1 1 1 1 5
                  sp2 = SourceSpan 1 2 1 2 6
                  node = AstNode 1 sym "Int" (stageA libInc)
                  idx = insertShard emptyIndex sym
                          [(sp, [RefSite 2 3 4 RCall], node)]
                          [(sp2, node)]
                  shards = Map.elems (epochShards idx)
              check ref "slice9-shard-valid"
                (not (null shards) && all validateShard shards
                 && validateShard emptyShard)
              check ref "negative-corrupt-shard"
                (decodeShardSummary "" == Nothing
                 && decodeShardSummary "SHARD1|1|2" == Nothing
                 && decodeShardSummary "SHARD1|a|b|c|d" == Nothing
                 && decodeShardSummary "SHARD1|0|0|0|0" == Nothing
                 && decodeShardSummary ("SHARD1|1|1|1|"
                                        ++ show (negate (1 :: Int))) == Nothing
                 && decodeShardSummary
                      (encodeShardSummary emptyShard) == Just (0, 0, 0))

              -- Negative (-): stale diagnostics, unknown files and
              -- unknown modules refuse with empty plans.
              check ref "negative-stale-diag"
                (workspacePlanEdit ws 9 bodyOnly == ([], False)
                 && workspaceRefreshDiagnostics ws [9] == []
                 && workspaceApplyDeclEdit ws 9 "x" bodyOnly []
                      == ([], ws)
                 && workspaceAbi ws 9 == Nothing
                 && mcpAbiDirty [("Lib", []), ("App", ["Lib"])]
                      oldHex newHex "Ghost" == []
                 && planAbiInvalidation
                      (buildModGraph [("Lib", [bootName])
                                     , ("App", ["Lib"])])
                      Map.empty Map.empty "Ghost" == [])
        (_lib, _app, _solo) -> check ref "slice9-real-extract-modules" False

  -- Repair latency: 51 chained ABI invalidation plans over a
  -- 200-module workspace hold p50 < 2 ms / p99 < 8 ms. The edited root
  -- is @M1@: every module transitively imports it, so the cascade cone
  -- is the whole workspace.
  let chainPairs = [("M" ++ show i, if i <= 1 then [] else ["M" ++ show (i - 1)])
                   | i <- [1 .. (200 :: Int)]]
      graph = buildModGraph chainPairs
      abiOf i = abiFingerprint [("f" ++ show i, Nothing, True)]
      oldAbi = Map.fromList [(m, abiOf i)
                            | (i, m) <- zip [1 :: Int ..] (map fst chainPairs)]
      newAbi = Map.insert "M1" (abiFingerprint [("f1", Just "Int", True)])
                 oldAbi
  case planAbiInvalidation graph oldAbi newAbi "M1" of
    [] -> check ref "slice9-repair-hit" False
    dirty -> do
      checkEq ref "slice9-repair-hit" 200 (length dirty)
      samples <- mapM (\_r -> benchPlan graph oldAbi newAbi "M1")
                   [1 .. (51 :: Int)]
      let ordered = sort samples
      case (atIx ordered 25, atIx ordered 50) of
        (Just median, Just p99) -> do
          putStrLn ("info - slice9-plan-ms-median=" ++ show median)
          putStrLn ("info - slice9-plan-ms-p99=" ++ show p99)
          check ref "slice9-repair-p50" (median < 2.0)
          check ref "slice9-repair-p99" (p99 < 8.0)
        (Nothing, _p99) -> check ref "slice9-repair-samples" False
        (_median, Nothing) -> check ref "slice9-repair-samples" False

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show passed ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure

-- | Hex digit check for the 32-hex archive interface digests.
isHexChar :: Char -> Bool
isHexChar c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Total head: the archive always ships a base module, but the
-- fallback keeps the loader total on an empty (already rejected) set.
headOr :: [BootIface] -> BootIface
headOr (b : _rest) = b
headOr [] = BootIface "" (replicate 32 '0') []
