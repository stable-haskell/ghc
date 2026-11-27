-- SPDX-License-Identifier: Apache-2.0
-- | Slice 7 verification for @ghcd@: multi-module @--lsp@\/@--mcp@
-- dependency-graph dirty propagation plus cross-module @ghcd --dap@
-- breakpoint binding and source-span resolution.
--
-- The multi-module half pins the import-DAG re-check plan
-- ('multiDirtyModules' over 'buildModGraph', the 'LspServer'
-- 'workspaceDirtyFiles' projection, and the 'mcpMultiDirty' shape):
-- an upstream signature or export change re-checks the edited module
-- plus every transitive importer, a signature-frozen edit re-checks
-- only the edited module, unknown modules plan nothing, cycles
-- terminate, and a 200-module repair plans in microseconds (well under
-- the @< 2 ms@ p50 \/ @< 8 ms@ p99 budget). The DAP half pins the
-- home-module directory ('bindModuleBreakpoints',
-- 'resolveFrameSpan'): binding and frame resolution name the exact
-- module\/line\/CCS frame across imported home modules and refuse
-- fail-closed on unknown modules and spans, while the wire still
-- refuses non-positive breakpoint lines.
--
-- See Note [Slice 7 multi-module dirty propagation] (in
-- IncrementalChecker), See Note [Slice 7 workspace dirty files] (in
-- LspServer), and See Note [Cross-module DAP binding] (in
-- GhcdDapEngine).
module Main (main) where

import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (sort)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import GhcdDapEngine
import GhcdDapJson (Json (..))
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

isOk :: DapResponse -> Bool
isOk (RespOk _) = True
isOk (RespError _) = False

payload :: DapResponse -> Maybe Json
payload (RespOk j) = Just j
payload (RespError _) = Nothing

-- | Field lookup with a 'JNull' fallback for shape comparisons.
lookupOrNull :: String -> [(String, Json)] -> Json
lookupOrNull k kvs = case lookup k kvs of
  Just v -> v
  Nothing -> JNull

-- | Total list index: 'Nothing' outside the slice (no partial '!!').
atIx :: [a] -> Int -> Maybe a
atIx [] _ = Nothing
atIx (x : xs) n
  | n <= 0 = Just x
  | otherwise = atIx xs (n - 1)

-- ------------------------------------------------------------ fixtures

-- | Chain @Main <- Lib <- App@ plus an unrelated module: only the
-- edited module's transitive importers may plan dirty.
chainGraph :: ModGraph
chainGraph = buildModGraph
  [ ("Main", [])
  , ("Lib", ["Main"])
  , ("App", ["Lib"])
  , ("Solo", [])
  ]

-- | Diamond: @Main@ imported by @LibA@ and @LibB@, both imported by
-- @App@.
diamondGraph :: ModGraph
diamondGraph = buildModGraph
  [ ("Main", [])
  , ("LibA", ["Main"])
  , ("LibB", ["Main"])
  , ("App", ["LibA", "LibB"])
  ]

-- | Three-file 'Workspace': @Main@, @Lib@ importing @Main@, @App@
-- importing @Lib@. Sources carry real import lines; no declarations
-- are needed for the dirty plan.
demoWorkspace :: Workspace
demoWorkspace =
  let w0 = emptyWorkspace
      w1 = workspaceAddFile w0 1 "module Main\n" [] [] [] []
      w2 = workspaceAddFile w1 2 "module Lib\nimport Main\n" [] [] [] []
      w3 = workspaceAddFile w2 3 "module App\nimport Lib\n" [] [] [] []
  in w3

-- | 200-module import chain for the repair-latency probe.
bigChain :: ModGraph
bigChain = buildModGraph
  ([("M1", [])] ++ [("M" ++ show n, ["M" ++ show (n - 1)]) | n <- [(2 :: Int) .. 200]])

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)

  -- Multi-module dirty propagation: signature/export change reaches
  -- exactly the transitive importers, never the whole workspace.
  checkEq ref "slice7-dirty-sig-change"
    ["Lib", "App"] (multiDirtyModules chainGraph "Lib" True)
  checkEq ref "slice7-dirty-frozen"
    ["Lib"] (multiDirtyModules chainGraph "Lib" False)
  checkEq ref "slice7-dirty-unrelated-clean"
    ["Main", "App", "Lib"] (multiDirtyModules chainGraph "Main" True)
  check ref "slice7-dirty-no-full-rebuild"
    (length (multiDirtyModules chainGraph "Lib" True) < 4)
  checkEq ref "slice7-dirty-diamond"
    ["App", "LibA", "LibB"] (modDependents diamondGraph "Main")
  checkEq ref "slice7-dirty-unknown"
    ([] :: [String]) (multiDirtyModules chainGraph "Nope" True)
  checkEq ref "slice7-dirty-unknown-frozen"
    ([] :: [String]) (multiDirtyModules chainGraph "Nope" False)
  checkEq ref "slice7-dirty-cycle"
    ["B"] (modDependents (buildModGraph [("A", ["B"]), ("B", ["A"])]) "A")
  checkEq ref "slice7-dirty-self-import"
    ([] :: [String]) (modDependents (buildModGraph [("A", ["A"])]) "A")

  -- LSP workspace projection: the edited file plus, on a signature
  -- change, exactly its transitive importers.
  checkEq ref "slice7-lsp-dirty-sig-change"
    [2, 3] (workspaceDirtyFiles demoWorkspace 2 True)
  checkEq ref "slice7-lsp-dirty-frozen"
    [2] (workspaceDirtyFiles demoWorkspace 2 False)
  checkEq ref "slice7-lsp-dirty-root"
    [1, 2, 3] (workspaceDirtyFiles demoWorkspace 1 True)
  checkEq ref "slice7-lsp-dirty-unknown-file"
    ([] :: [FileId]) (workspaceDirtyFiles demoWorkspace 9 True)
  checkEq ref "slice7-lsp-imports"
    ["Data.Map", "Lib"]
    (importsOf "import qualified Data.Map as M\nimport Lib\nx = 1\n")
  checkEq ref "slice7-lsp-definition-unknown-file"
    ([] :: [(FileId, Int, Int)]) (workspaceDefinition demoWorkspace 9 1 1)
  check ref "slice7-lsp-diagnostics-total"
    (workspaceDiagnostics demoWorkspace == workspaceDiagnostics demoWorkspace)

  -- Repair latency: 51 chained repairs over 200 modules; the median
  -- must hold p50 < 2 ms and every sample p99 < 8 ms.
  samples <- mapM (\_rep -> benchRepair bigChain) [1 .. (51 :: Int)]
  let ordered = sort samples
  case (atIx ordered 25, atIx ordered 50) of
    (Just median, Just p99) -> do
      putStrLn ("info - slice7-repair-ms-median=" ++ show median)
      putStrLn ("info - slice7-repair-ms-p99=" ++ show p99)
      check ref "slice7-repair-p50" (median < 2.0)
      check ref "slice7-repair-p99" (p99 < 8.0)
    (Nothing, _) -> check ref "slice7-repair-samples" False
    (_, Nothing) -> check ref "slice7-repair-samples" False

  -- Cross-module DAP binding: exact module\/line binding across
  -- imported home modules, fail-closed otherwise.
  checkEq ref "slice7-xmod-bind-ok"
    (Right [("Lib", 5), ("Lib", 7)])
    (bindModuleBreakpoints demoHomeModules "Lib" [5, 7])
  checkEq ref "slice7-xmod-bind-path"
    (Right [("Lib", 5)])
    (bindModuleBreakpoints demoHomeModules "src/Lib.hs" [5])
  checkEq ref "slice7-xmod-bind-bare"
    (Right [("Main", 9)])
    (bindModuleBreakpoints demoHomeModules "Main" [9])
  checkEq ref "slice7-xmod-bind-clear"
    (Right ([] :: [(String, Int)]))
    (bindModuleBreakpoints demoHomeModules "Lib" [])
  checkEq ref "slice7-xmod-bind-unknown-module"
    (Left "unknown module Nope")
    (bindModuleBreakpoints demoHomeModules "Nope" [1])
  checkEq ref "slice7-xmod-bind-unknown-span"
    (Left "unknown span Lib:99")
    (bindModuleBreakpoints demoHomeModules "Lib" [99])
  checkEq ref "slice7-xmod-resolve-ok"
    (Right ("Lib", 5, "Lib.frame (Lib.hs:5:1)"))
    (resolveFrameSpan demoHomeModules "Lib.hs" 5)
  checkEq ref "slice7-xmod-resolve-unknown-module"
    (Left "unknown module Nope")
    (resolveFrameSpan demoHomeModules "Nope" 1)
  checkEq ref "slice7-xmod-resolve-unknown-span"
    (Left "unknown span Main:99")
    (resolveFrameSpan demoHomeModules "Main" 99)

  -- Cross-module stack: the parked fiber spans Main and Lib, and every
  -- observer names the exact module\/line\/CCS frame.
  let (_, rXSt) = dispatch crossModuleLiveSession (ReqStackTrace 1)
  case payload rXSt of
    Just (JObj [("stackFrames", JArr frs), ("totalFrames", JNum 2)]) -> do
      checkEq ref "slice7-xmod-frames-count" 2 (length frs)
      case frs of
        (JObj f1 : JObj f2 : _) -> do
          checkEq ref "slice7-xmod-frame1-names-main"
            [JStr "main", JStr "Main.main (Main.hs:9:1)", JNum 9, JStr "Lib.helper"]
            [ lookupOrNull "name" f1, lookupOrNull "provenance" f1
            , lookupOrNull "line" f1, lookupOrNull "callTarget" f1 ]
          checkEq ref "slice7-xmod-frame2-names-lib"
            [JStr "helper", JStr "Lib.helper (Lib.hs:5:3)", JNum 5, JNull]
            [ lookupOrNull "name" f2, lookupOrNull "provenance" f2
            , lookupOrNull "line" f2, lookupOrNull "callTarget" f2 ]
        _short -> check ref "slice7-xmod-frames-shape" False
    _unexpected -> check ref "slice7-xmod-stacktrace-shape" False
  let (_, rXScopes) = dispatch crossModuleLiveSession (ReqScopes 1 2)
  check ref "slice7-xmod-scopes-lib-frame" (isOk rXScopes)
  let (_, rXEval) = dispatch crossModuleLiveSession (ReqEvaluate 1 "Main.x" False)
  checkEq ref "slice7-xmod-evaluate-peek"
    (RespOk (JObj [("result", JStr "<thunk: Main.x +env(1W,2R)>"), ("type", JStr "thunk")]))
    rXEval
  let (sXStep, _) = dispatch crossModuleLiveSession (ReqStepIn 1)
  let (_, rXStepSt) = dispatch sXStep (ReqStackTrace 1)
  case payload rXStepSt of
    Just (JObj [("stackFrames", JArr (JObj top : _)), ("totalFrames", JNum 3)]) ->
      checkEq ref "slice7-xmod-stepin-names-lib"
        (Just (JStr "Lib.helper")) (lookup "name" top)
    _unexpected -> check ref "slice7-xmod-stepin-shape" False
  let (_, rXBad) = dispatch crossModuleLiveSession (ReqStackTrace 99)
  check ref "slice7-xmod-unknown-thread" (not (isOk rXBad))

  -- Wire-level span refusal: non-positive lines fail closed and leave
  -- the session untouched; clearing still works.
  let (_, rBadLine) = dispatch emptySession (ReqSetBreakpoints "Main.hs" [0])
  case rBadLine of
    RespError msg -> checkEq ref "slice7-wire-bad-line" "bad breakpoint line 0" msg
    RespOk _payload -> check ref "slice7-wire-bad-line-refuses" False
  let (sNeg, rNegLine) =
        dispatch emptySession (ReqSetBreakpoints "Main.hs" [5, -2])
  case rNegLine of
    RespError msg -> checkEq ref "slice7-wire-negative-line" "bad breakpoint line -2" msg
    RespOk _payload -> check ref "slice7-wire-negative-line-refuses" False
  check ref "slice7-wire-session-untouched" (sNeg == emptySession)
  let (_, rClear) = dispatch emptySession (ReqSetBreakpoints "Main.hs" [])
  check ref "slice7-wire-clear-ok" (isOk rClear)

  -- POSITIVE (+) valid-corpus boundary: the exact multi-module chain
  -- plus the exact cross-module bind resolve over the valid home set.
  checkEq ref "positive-chain-boundary"
    ["Main", "App", "Lib"] (multiDirtyModules chainGraph "Main" True)
  checkEq ref "positive-xmod-bind-boundary"
    (Right [("Lib", 5), ("Lib", 7)])
    (bindModuleBreakpoints demoHomeModules "Lib.hs" [5, 7])

  -- NEGATIVE (-) adversarial boundary: dangling import edges, unknown
  -- modules, and out-of-span lines all fail closed deterministically.
  checkEq ref "negative-dangling-import"
    (["App"] :: [String])
    (multiDirtyModules (buildModGraph [("App", ["Ghost"])]) "App" True)
  checkEq ref "negative-unknown-module"
    (Left "unknown module Ghost")
    (bindModuleBreakpoints demoHomeModules "Ghost" [1])
  checkEq ref "negative-unknown-span"
    (Left "unknown span Lib:0")
    (bindModuleBreakpoints demoHomeModules "Lib" [0])

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show passed ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure

-- | One timed chained repair: plan the 200-module cone and force the
-- spine. Returns elapsed milliseconds.
benchRepair :: ModGraph -> IO Double
benchRepair g = do
  t0 <- getCurrentTime
  let dirty = multiDirtyModules g "M1" True
      n = length dirty
  n `seq` do
    t1 <- getCurrentTime
    return (realToFrac (diffUTCTime t1 t0) * 1000)
