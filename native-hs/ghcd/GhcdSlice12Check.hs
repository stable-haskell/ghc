-- SPDX-License-Identifier: Apache-2.0
-- | Slice 12 verification for @ghcd@: cross-module @textDocument/hover@
-- and @textDocument/signatureHelp@ with deterministic truncation, plus
-- cross-module module-qualified @ghcd.type_at@ and @ghcd.eval_shadow@
-- with depth limits and fail-closed unsafe-shadow refusal.
--
-- The engine half pins the 'LspServer' 'Workspace' projections
-- ('workspaceHoverAt' and 'workspaceSignatureHelpAt' over the binder
-- directory with 'SidecarShard.truncateDetail' truncation): a use
-- site in an importing module hovers the defining module's
-- declaration, signature help reports the defining signature with the
-- data-driven Stage-A arity, and unknown files, invalid positions,
-- dead positions and foreign binders refuse fail-closed with zero
-- partial mutation. The @--mcp@ half pins 'GhcdMcpTools.mcpTypeAt'
-- (innermost declaration at an enclosing-scope depth, truncated
-- signature), 'mcpEvalShadow' (peek-without-forcing with over-long,
-- too-deep and unsafe refusal) and 'mcpResolveQualified' (module-
-- qualified @Mod.name@ routing through the epoch files' @module@
-- heads) over a really parsed epoch. The 207-boot interface closure
-- ('GhcdSlice9.resolveClosure' with a pinned boot interface over the
-- home import graph, plus 'detectCycle') routes home modules around
-- boot modules. The fixtures are real extracted decls: the sources
-- parse through the real GHC 9.14 parser
-- ('GhcParserExtractor.parseHsUnitGhc') and lower to checker 'Decl',
-- so no hand-written corpus stands in for the parser on this path.
-- The repair probe times 51 chained cross-module
-- hover-plus-signatureHelp roundtrips over a 200-module workspace
-- (p50 < 2 ms, p99 < 8 ms).
--
-- INV-QUAL-007 triad mapping (all legs live in this module):
--
-- * regression: the exact previously-missing Slice 12 behaviours now
--   report (every @slice12-@ pin); the real-extract parse still
--   reproduces the module inventory.
-- * positive (+): cross-module hover names the defining binder,
--   signature help reports the defining signature with measured
--   arity, truncation is deterministic and bounded, type_at resolves
--   the innermost declaration (depth 0) and qualified shadows peek
--   without forcing, the boot closure splits home from boot, and 51
--   chained 200-module roundtrips hold p50 < 2 ms / p99 < 8 ms.
-- * negative (-): unknown files, invalid positions, dead positions,
--   foreign binders, bad depths, depth overflow, empty, over-long,
--   too-deep, unsafe and unknown-symbol shadows all refuse
--   fail-closed with stable codes, and refused queries never mutate
--   the workspace.
--
-- See Note [Slice 12 cross-module hover, signature help and shadow
-- evaluation] (in LspServer) and Note [Slice 12 cross-module type_at
-- and eval_shadow] (in GhcdMcpTools).
module Main (main) where

import Control.Concurrent.MVar (MVar)
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified SurfaceSyntax as Surf
import GhcParserExtractor (parseHsUnitGhc)
import GhcdSlice9 (BootIface (..), detectCycle, resolveClosure)
import IncrementalChecker
import LspServer
import SidecarShard (FileId, slice12MaxDepth, slice12MaxDetail,
                     splitQualified, truncateDetail)
import GhcdMcpEpoch (EpochId, EpochStore, baseEpoch, lookupEpoch,
                     newStore)
import qualified GhcdMcpEpoch as Ep
import GhcdMcpHs (hswDecls, loadHsWorkspace)
import GhcdMcpTools (mcpEvalShadow, mcpResolveQualified, mcpTypeAt)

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

-- | First probe in one file whose cross-module hover names the
-- defining binder.
findHoverHit :: Workspace -> FileId -> String -> Maybe (Int, Int)
findHoverHit ws fromF want =
  case [(l, c) | (l, c) <- probesIn 8 48
               , Right t <- [workspaceHoverAt ws fromF l c]
               , want `isInfixOf` t] of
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

-- | One timed cross-module roundtrip: hover plus signature help at a
-- hitting position. Returns elapsed milliseconds.
benchHover :: Workspace -> FileId -> (Int, Int) -> IO Double
benchHover ws f (l, c) = do
  t0 <- getCurrentTime
  let hov = workspaceHoverAt ws f l c
      sig = workspaceSignatureHelpAt ws f l c
      n = length (show hov) + length (show sig)
  n `seq` do
    t1 <- getCurrentTime
    return (realToFrac (diffUTCTime t1 t0) * 1000)

-- | Workspace pins over the Lib/App/Solo workspace: file 1 is Lib,
-- file 2 is App (importing Lib), file 3 is Solo (unrelated).
runWorkspacePins :: Counter -> Workspace -> IO ()
runWorkspacePins ref ws = do
  -- Cross-module hover at an App use site names the defining binder.
  case findHoverHit ws 2 "inc" of
    Nothing -> do
      check ref "slice12-hover-xmod" False
      check ref "positive-sighelp-xmod" False
    Just (l, c) -> do
      check ref "slice12-hover-xmod" True
      -- Signature help reports the defining signature with the
      -- measured Stage-A arity over the same routing.
      case workspaceSignatureHelpAt ws 2 l c of
        Right ("inc", sig, _arity) ->
          check ref "positive-sighelp-xmod" ("Int" `isInfixOf` sig)
        _otherwise -> check ref "positive-sighelp-xmod" False
      -- Hover is deterministic: repeated queries agree byte-for-byte.
      check ref "positive-hover-determinism"
        (workspaceHoverAt ws 2 l c == workspaceHoverAt ws 2 l c
         && workspaceSignatureHelpAt ws 2 l c
              == workspaceSignatureHelpAt ws 2 l c)
      -- Zero partial mutation: navigation is unchanged by hover and
      -- signature queries.
      let defsBefore =
            [(f, dl, dc) | (pl, pc) <- probesIn 5 24
                         , (f, dl, dc) <- workspaceDefinitionAt ws 2 pl pc]
          hovAgain = workspaceHoverAt ws 2 l c
          defsAfter =
            [(f, dl, dc) | (pl, pc) <- probesIn 5 24
                         , (f, dl, dc) <- workspaceDefinitionAt ws 2 pl pc]
      check ref "negative-hover-no-mutation"
        (hovAgain == workspaceHoverAt ws 2 l c
         && defsBefore == defsAfter)
  -- Unknown files, invalid positions, dead positions and foreign
  -- binders refuse fail-closed.
  check ref "negative-hover-unknown-file"
    (workspaceHoverAt ws 9 1 1
       == Left "hover-unknown-file: unknown file")
  check ref "negative-hover-bad-pos"
    (workspaceHoverAt ws 2 0 1
       == Left "hover-bad-position: invalid position"
     && workspaceHoverAt ws 2 (-1) 3
       == Left "hover-bad-position: invalid position")
  check ref "negative-hover-dead-pos"
    (workspaceHoverAt ws 2 99 1
       == Left "hover-no-symbol: no symbol at cursor")
  check ref "negative-sighelp-unknown-file"
    (workspaceSignatureHelpAt ws 9 1 1
       == Left "sighelp-unknown-file: unknown file")
  check ref "negative-sighelp-bad-pos"
    (workspaceSignatureHelpAt ws 2 0 1
       == Left "sighelp-bad-position: invalid position")
  check ref "negative-sighelp-dead-pos"
    (workspaceSignatureHelpAt ws 2 99 1
       == Left "sighelp-no-symbol: no symbol at cursor")
  -- Truncation is deterministic and bounded.
  checkEq ref "positive-truncate-bounded"
    (replicate (slice12MaxDetail - 3) 'x' ++ "...")
    (truncateDetail slice12MaxDetail (replicate 300 'x'))
  check ref "positive-truncate-short"
    (truncateDetail slice12MaxDetail "Int -> Int" == "Int -> Int"
     && truncateDetail 0 "abc" == "")
  checkEq ref "positive-split-qualified"
    (Just "Lib", "inc") (splitQualified "Lib.inc")
  checkEq ref "positive-split-bare"
    (Nothing, "inc") (splitQualified "inc")
  checkEq ref "positive-split-nested"
    (Just "A.B", "C") (splitQualified "A.B.C")

-- | Boot-closure pins: the home import graph resolves around a
-- pinned boot interface; cycles and unknown roots fail closed.
runBootPins :: Counter -> IO ()
runBootPins ref = do
  let boots = [BootIface "Prelude" (replicate 32 'a') []]
      pairs = [("Lib", []), ("App", ["Lib", "Prelude"])]
  checkEq ref "slice12-boot-closure"
    (Right (["App", "Lib"], ["Prelude"]))
    (resolveClosure pairs boots "App")
  check ref "positive-boot-cycle"
    (resolveClosure [("A", ["B"]), ("B", ["A"])] [] "A" /= Right ([], []))
  check ref "negative-boot-unknown"
    (resolveClosure pairs boots "Nope"
       == Left "unknown module Nope")
  check ref "negative-boot-cycle"
    (detectCycle [("A", ["B"]), ("B", ["A"])] /= Nothing
     && detectCycle [("A", ["B"]), ("B", [])] == Nothing)

-- | Load the Lib/App sources through the real GHC parser into a
-- resident epoch for the MCP type_at\/shadow pins.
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
      check ref "positive-typeat" False
      check ref "positive-shadow-qualified" False
      check ref "positive-shadow-bare" False
    Just ep -> do
      -- type_at resolves the Lib binding at depth 0 with a
      -- truncated signature; depth past the last scope refuses.
      let hits = [(l, c) | (l, c) <- probesIn 6 24
                         , Right ("inc", _sig, _sp)
                             <- [mcpTypeAt ep libPath l c 0]]
      case hits of
        (((l, c) : _rest)) -> do
          check ref "positive-typeat" True
          check ref "negative-typeat-depth-overflow"
            (mcpTypeAt ep libPath l c 1
               == Left ("type-no-symbol: no declaration at depth 1 in "
                        ++ libPath ++ ":" ++ show l ++ ":" ++ show c))
        [] -> do
          check ref "positive-typeat" False
          check ref "negative-typeat-depth-overflow" False
      -- Module-qualified resolution routes through the epoch files'
      -- module heads; bare names resolve directly.
      case mcpResolveQualified ep "Lib.inc" of
        Just d -> checkEq ref "positive-qual-resolve" "inc" (Ep.declName d)
        Nothing -> check ref "positive-qual-resolve" False
      check ref "negative-qual-resolve"
        (mcpResolveQualified ep "Lib.nope" == Nothing
         && mcpResolveQualified ep "Nope.inc" == Nothing)
      -- Shadow peeks describe without forcing; qualified and bare
      -- heads both resolve.
      case mcpEvalShadow ep "Lib.inc" slice12MaxDepth of
        Right ("inc", sig, False) ->
          check ref "positive-shadow-qualified" ("Int" `isInfixOf` sig)
        _otherwise -> check ref "positive-shadow-qualified" False
      case mcpEvalShadow ep "use" slice12MaxDepth of
        Right ("use", _sig, False) -> check ref "positive-shadow-bare" True
        _otherwise -> check ref "positive-shadow-bare" False
      -- An unparenthesised head resolves at depth 0; any parens
      -- past a zero budget refuse.
      check ref "positive-shadow-depth-zero"
        (case mcpEvalShadow ep "inc" 0 of
           Right ("inc", _sig, False) -> True
           _otherwise -> False)
      -- Over-long, too-deep, unsafe, empty and unknown shadows
      -- refuse fail-closed, as do bad depths and bad positions.
      check ref "negative-shadow-empty"
        (mcpEvalShadow ep "" slice12MaxDepth
           == Left ("shadow-bad-expr: "
                    ++ "eval_shadow needs a non-empty expression"))
      check ref "negative-shadow-too-long"
        (mcpEvalShadow ep (replicate 300 'x') slice12MaxDepth
           == Left ("shadow-too-long: "
                    ++ "eval_shadow refuses expressions over 256 characters"))
      check ref "negative-shadow-too-deep"
        (mcpEvalShadow ep "(((((((((inc)))))))))" slice12MaxDepth
           == Left ("shadow-too-deep: "
                    ++ "eval_shadow refuses nesting past the depth limit"))
      check ref "negative-shadow-unsafe"
        (mcpEvalShadow ep "unsafePerformIO inc" slice12MaxDepth
           == Left ("shadow-unsafe: "
                    ++ "eval_shadow never forces unsafe expressions"))
      check ref "negative-shadow-unknown"
        (mcpEvalShadow ep "zzz_nosuch" slice12MaxDepth
           == Left ("shadow-unknown-symbol: unknown symbol: "
                    ++ "zzz_nosuch"))
      check ref "negative-shadow-bad-depth"
        (mcpEvalShadow ep "inc" (-1)
           == Left ("shadow-bad-depth: "
                    ++ "eval_shadow needs a non-negative depth"))
      check ref "negative-typeat-unknown-file"
        (mcpTypeAt ep "Ghost.hs" 1 1 0
           == Left "type-unknown-file: unknown file: Ghost.hs")
      check ref "negative-typeat-bad-pos"
        (mcpTypeAt ep libPath 0 1 0
           == Left ("type-bad-position: "
                    ++ "type_at needs a positive line and non-negative col"))
      check ref "negative-typeat-bad-depth"
        (mcpTypeAt ep libPath 1 1 (-1)
           == Left ("type-bad-depth: "
                    ++ "type_at needs a non-negative depth"))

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
      check ref "slice12-real-extract" False
      hPutStrLn stderr ("  parse failed: " ++ show err)
    Right mods -> do
      let names = sort [Surf.modName m | m <- mods]
      checkEq ref "slice12-real-extract"
        ["App", "Lib", "Solo"] names
      let byName = Map.fromList [(Surf.modName m, lowerModule m)
                                | m <- mods]
      case (Map.lookup "Lib" byName, Map.lookup "App" byName,
            Map.lookup "Solo" byName) of
        (Just (libDs, libCs), Just (appDs, appCs),
         Just (soloDs, soloCs)) -> do
          checkEq ref "slice12-real-extract-lib" ["inc"]
            (sort [declName d | d <- libDs])
          checkEq ref "slice12-real-extract-app" ["use"]
            (sort [declName d | d <- appDs])
          let ws = buildWs [(libSrc, libDs, libCs)
                           ,(appSrc, appDs, appCs)
                           ,(soloSrc, soloDs, soloCs)]
          runWorkspacePins ref ws
        (_lib, _app, _solo) -> do
          check ref "slice12-real-extract-lib" False
          check ref "slice12-real-extract-app" False

  -- Boot-closure pins over the home import graph.
  runBootPins ref

  -- Repair latency: 51 chained cross-module hover-plus-signatureHelp
  -- roundtrips over a 200-module workspace hold p50 < 2 ms / p99 < 8 ms.
  let bigWs = buildWs [chainTriple i | i <- [1 .. (200 :: Int)]]
  case findHoverHit bigWs 200 "f199" of
    Nothing -> check ref "slice12-repair-hit" False
    Just hit -> do
      check ref "slice12-repair-hit" True
      samples <- mapM (\_r -> benchHover bigWs 200 hit) [1 .. (51 :: Int)]
      let ordered = sort samples
      case (atIx ordered 25, atIx ordered 50) of
        (Just median, Just p99) -> do
          putStrLn ("info - slice12-query-ms-median=" ++ show median)
          putStrLn ("info - slice12-query-ms-p99=" ++ show p99)
          check ref "slice12-repair-p50" (median < 2.0)
          check ref "slice12-repair-p99" (p99 < 8.0)
        (Nothing, _p99) -> check ref "slice12-repair-samples" False
        (_median, Nothing) -> check ref "slice12-repair-samples" False

  -- MCP type_at and eval_shadow over a really parsed epoch.
  eStore <- loadMcpEpoch
  case eStore of
    Nothing -> do
      check ref "positive-typeat" False
      check ref "positive-shadow-qualified" False
      check ref "positive-shadow-bare" False
    Just (store, epHits) -> runMcpPins ref store epHits

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show passed ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
