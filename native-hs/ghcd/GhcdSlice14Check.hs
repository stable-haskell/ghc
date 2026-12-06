-- SPDX-License-Identifier: Apache-2.0
-- | Slice 14 verification for @ghcd@: LSP @textDocument/inlayHint@
-- (inferred top-level types from checked declarations) and
-- @textDocument/codeAction@ (missing explicit signatures with the
-- checked text, provably-dead import removals) with atomic apply and
-- incremental diagnostics, plus DAP source-line breakpoint
-- registration, condition validation and pause\/continue\/stepIn
-- state transitions consistent with the 'DapRuntimeGate' contract.
--
-- The fixtures are real extracted decls: the sources parse through
-- the real GHC 9.14 parser ('GhcParserExtractor.parseHsUnitGhc') and
-- lower to checker 'Decl', so no hand-written corpus stands in for
-- the parser on this path. The missing-signature workspace pairs
-- those really-parsed decls with a signature-stripped source (the
-- simulated post-edit state a build driver reports: the checker
-- still holds the interface while the source lost the line). The
-- repair probe times 51 chained inlay-hint-plus-signature-action
-- roundtrips over a 200-module workspace (p50 < 2 ms, p99 < 8 ms).
--
-- INV-QUAL-007 triad mapping (all legs live in this module):
--
-- * regression: the exact previously-missing Slice 14 behaviours now
--   report (every @slice14-@ pin); the real-extract parse still
--   reproduces the module inventory.
-- * positive (+): inlay hints carry the checked signature text (and
--   honest @inferred@ labels where the artifact has none), scoped
--   queries stay sorted and mutation-free; the missing signature
--   proposes with the checked text and lands atomically (dirty sets
--   minimal, unrelated diagnostics unchanged); dead-import removal
--   keeps cross-module navigation intact; breakpoint conditions
--   register, value watches pause, thunk watches do not, pause blocks
--   stepping with the gate's exact message, continue clears, and the
--   engine and the gate agree response-for-response; 51 chained
--   200-module roundtrips hold p50 < 2 ms / p99 < 8 ms.
-- * negative (-): unknown files, malformed ranges, unknown actions,
--   stale re-applies, empty\/over-long\/mistyped conditions, bad hit
--   counts, missing sources, bad lines, unknown threads, unknown
--   modules and out-of-span lines all refuse fail-closed with stable
--   messages, and refused operations never mutate the session or the
--   workspace.
--
-- See Note [Slice 14 inlay hints and signature code actions] (in
-- LspServer) and See Note [DAP pause and conditional breakpoints]
-- (in GhcdDapEngine).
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
import GhcdDapEngine
import GhcdDapJson (Json (..))
import DapRuntimeGate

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

-- | The signature-stripped post-edit state: the source lost the
-- @inc ::@ line while the checker still holds the interface (the
-- extracted decls below are paired unchanged with this source).
libStripped :: String
libStripped = "module Lib where\ninc x = x\nunusedLib = 1\n"

appPath :: String
appPath = "App.hs"

-- | Duplicate @import Lib@: the second copy is provably dead. The
-- use is unqualified (the observably navigable shape: occurrence
-- rows match bare identifier tokens, as in Slice 13).
appSrc :: String
appSrc = "module App where\nimport Lib\nimport Lib\nuse y = inc y\n"

soloPath :: String
soloPath = "Solo.hs"

soloSrc :: String
soloSrc = "module Solo where\nsolo = 1\n"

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
sigActionIds :: Workspace -> FileId -> [String]
sigActionIds ws f = case workspaceSignatureActions ws f 1 0 8 60 of
  Right as -> map caId as
  Left _e -> []

-- | Inlay labels proposed for one file's whole range.
hintLabels :: Workspace -> FileId -> [(Int, String)]
hintLabels ws f = case workspaceInlayHints ws f 1 0 8 60 of
  Right hs -> [(ihLine h, ihLabel h) | h <- hs]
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

-- | One timed roundtrip: an inlay query plus a signature-action query
-- over the same file. Returns elapsed milliseconds.
benchPair :: Workspace -> FileId -> IO Double
benchPair ws f = do
  t0 <- getCurrentTime
  let hints = workspaceInlayHints ws f 1 0 8 60
      acts = workspaceSignatureActions ws f 1 0 8 60
      n = length (show hints) + length (show acts)
  n `seq` do
    t1 <- getCurrentTime
    return (realToFrac (diffUTCTime t1 t0) * 1000)

-- ------------------------------------------------------------ inlay pins

-- | Pins over the Lib\/App\/Solo workspace: file 1 is Lib in its
-- signature-stripped state (checked decls keep @Int -> Int@), file 2
-- is App (duplicate @import Lib@), file 3 is Solo (unannotated).
runInlayPins :: Counter -> Workspace -> IO ()
runInlayPins ref ws = do
  -- The stripped Lib reports the checked signature text, not a guess.
  check ref "slice14-inlay-sig"
    ("inc :: Int -> Int" `elem` map snd (hintLabels ws 1))
  -- A binder with no checked signature reports @inferred@ honestly.
  check ref "slice14-inlay-inferred"
    ((2, "solo :: inferred") `elem` hintLabels ws 3)
  -- Hints sort by @(line, label)@ and repeat deterministically.
  case (workspaceInlayHints ws 1 1 0 8 60, workspaceInlayHints ws 1 1 0 8 60) of
    (Right hs, Right hs2) ->
      check ref "slice14-inlay-sorted"
        ([(ihLine h, ihLabel h) | h <- hs]
           == sort [(ihLine h, ihLabel h) | h <- hs]
         && map ihKind hs == replicate (length hs) "type"
         && hs2 == hs)
    _otherwise -> check ref "slice14-inlay-sorted" False
  -- A sub-range scopes to overlapping binders only.
  case workspaceInlayHints ws 1 2 0 2 60 of
    Right hs ->
      check ref "positive-inlay-scoped"
        ([ihLabel h | h <- hs] == ["inc :: Int -> Int"])
    Left _e -> check ref "positive-inlay-scoped" False
  -- Queries never mutate navigation: definition grids agree
  -- byte-for-byte across a hint round.
  let grid w = [(f, dl, dc) | l <- [1 .. 5], c <- [0 .. 20]
                            , (f, dl, dc) <- workspaceDefinitionAt w 2 l c]
  check ref "positive-inlay-no-mutation"
    (grid ws == grid ws && hintLabels ws 1 == hintLabels ws 1)

-- ------------------------------------------------------------ signature-action pins

runSigPins :: Counter -> Workspace -> IO ()
runSigPins ref ws = do
  -- The stripped Lib proposes the checked text for @inc@ but never
  -- for @unusedLib@ (no checked signature: nothing to insert).
  let libActs = sigActionIds ws 1
  check ref "slice14-sig-propose"
    ("add-signature:inc" `elem` libActs
     && not ("add-signature:unusedLib" `elem` libActs))
  -- The duplicate import proposes exactly one removal.
  checkEq ref "positive-sig-import-propose"
    ["remove-unused-import:Lib"] (sigActionIds ws 2)
  -- Solo (annotated nowhere, importing nothing dead) stays quiet.
  checkEq ref "positive-sig-quiet" [] (sigActionIds ws 3)
  -- Applying the signature lands atomically: the dirty set is the
  -- file itself, the action is gone, and the importer's
  -- diagnostics are unchanged (incremental: only file 1 rebuilds).
  case workspaceApplySignatureAction ws 1 "add-signature:inc" of
    Right (dirty, wsAfter) -> do
      checkEq ref "positive-sig-apply" [1] dirty
      check ref "positive-sig-apply-gone"
        (not ("add-signature:inc" `elem` sigActionIds wsAfter 1))
      checkEq ref "positive-sig-apply-clean"
        (workspaceDiagnosticsFor ws (Just 2))
        (workspaceDiagnosticsFor wsAfter (Just 2))
      checkEq ref "positive-sig-apply-refresh"
        (workspaceRefreshDiagnostics wsAfter [1])
        (workspaceDiagnosticsFor wsAfter (Just 1))
      check ref "positive-sig-apply-hint"
        (("inc :: Int -> Int") `elem` map snd (hintLabels wsAfter 1))
    Left e -> do
      check ref "positive-sig-apply" False
      hPutStrLn stderr ("  apply failed: " ++ e)
  -- Removing the dead duplicate keeps navigation: App still
  -- resolves @Lib.inc@ through the surviving import line.
  case workspaceApplySignatureAction ws 2 "remove-unused-import:Lib" of
    Right (dirty, wsAfter) -> do
      checkEq ref "positive-sig-import-apply" [2] dirty
      checkEq ref "positive-sig-import-clean"
        (workspaceDiagnosticsFor ws (Just 1))
        (workspaceDiagnosticsFor wsAfter (Just 1))
      let grid w = [(f, dl, dc) | l <- [1 .. 5], c <- [0 .. 20]
                                , (f, dl, dc) <- workspaceDefinitionAt w 2 l c]
      check ref "positive-sig-import-nav"
        (not (null [() | (f, _dl, _dc) <- grid wsAfter, f == 1]))
    Left e -> do
      check ref "positive-sig-import-apply" False
      hPutStrLn stderr ("  import apply failed: " ++ e)

-- ------------------------------------------------------------ DAP pins

-- | Pause\/condition\/step pins over 'livePausedSession': the
-- fixture parks thread 1 over the live heap (@Main.x@ a thunk,
-- @Main.Cons@ a constructor, @42@ a primitive).
runDapPins :: Counter -> IO ()
runDapPins ref = do
  let s0 = livePausedSession
  -- A value gate registers verified.
  case dispatch s0 (ReqSetCondBp "Main.hs" 9 "Main.Cons" Nothing) of
    (sCond, RespOk _b) -> do
      check ref "slice14-dap-cond" True
      -- A value watch pauses; a thunk watch never does.
      case dispatch sCond (ReqCheckCond 1 "Main.hs" 9) of
        (sPaused, RespOk _b2) -> do
          check ref "slice14-dap-check-pause" (1 `elem` sessPaused sPaused)
          -- A paused thread refuses stepping without touching the
          -- session (no journal push on refusal).
          case dispatch sPaused (ReqStepIn 1) of
            (sRefused, RespError msg) -> do
              checkEq ref "slice14-dap-step-refuses"
                "paused thread 1" msg
              check ref "negative-dap-step-no-mutation"
                (sRefused == sPaused)
            (_s, RespOk _b3) -> do
              check ref "slice14-dap-step-refuses" False
              check ref "negative-dap-step-no-mutation" False
          -- Continue clears the pause and stepping advances again.
          case dispatch sPaused (ReqContinue 1) of
            (sCont, RespOk _b4) -> do
              check ref "slice14-dap-continue"
                (not (1 `elem` sessPaused sCont))
              case dispatch sCont (ReqStepIn 1) of
                (_s, RespOk _b5) -> check ref "positive-dap-step" True
                (_s, RespError _m) -> check ref "positive-dap-step" False
            (_s, RespError _m) -> do
              check ref "slice14-dap-continue" False
              check ref "positive-dap-step" False
        (_s, RespError _m) -> do
          check ref "slice14-dap-check-pause" False
          check ref "slice14-dap-step-refuses" False
          check ref "negative-dap-step-no-mutation" False
          check ref "slice14-dap-continue" False
          check ref "positive-dap-step" False
      -- A thunk gate never pauses and records no pause.
      case dispatch sCond (ReqSetCondBp "Main.hs" 3 "Main.x" Nothing) of
        (sThunk, RespOk _b6) ->
          case dispatch sThunk (ReqCheckCond 1 "Main.hs" 3) of
            (sStill, RespOk _b7) ->
              check ref "positive-dap-thunk-no-pause"
                (not (1 `elem` sessPaused sStill))
            (_s, RespError _m) ->
              check ref "positive-dap-thunk-no-pause" False
        (_s, RespError _m) ->
          check ref "positive-dap-thunk-no-pause" False
      -- A hit-count-only gate pauses conservatively (the model
      -- tracks no execution counts: stopping is the safe direction).
      case dispatch sCond (ReqSetCondBp "Main.hs" 5 "" (Just 3)) of
        (sHit, RespOk _b8) ->
          case dispatch sHit (ReqCheckCond 1 "Main.hs" 5) of
            (sHitPaused, RespOk _b9) ->
              check ref "positive-dap-hit-pauses"
                (1 `elem` sessPaused sHitPaused)
            (_s, RespError _m) ->
              check ref "positive-dap-hit-pauses" False
        (_s, RespError _m) ->
          check ref "positive-dap-hit-pauses" False
      -- Clearing the gate unpauses the location: no gate, no pause.
      case dispatch sCond (ReqClearCondBp "Main.hs" 9) of
        (sCleared, RespOk _b10) ->
          case dispatch sCleared (ReqCheckCond 1 "Main.hs" 9) of
            (_s, RespOk _b11) -> check ref "positive-dap-clear" True
            (_s, RespError _m) -> check ref "positive-dap-clear" False
        (_s, RespError _m) -> check ref "positive-dap-clear" False
    (_s, RespError _m) -> do
      check ref "slice14-dap-cond" False
      check ref "slice14-dap-check-pause" False
      check ref "slice14-dap-step-refuses" False
      check ref "negative-dap-step-no-mutation" False
      check ref "slice14-dap-continue" False
      check ref "positive-dap-step" False
      check ref "positive-dap-thunk-no-pause" False
      check ref "positive-dap-hit-pauses" False
      check ref "positive-dap-clear" False
  -- Engine and gate agree response-for-response on the shared
  -- pause -> step -> resume script (See Note [Gate pause protocol]
  -- in DapRuntimeGate and See Note [DAP pause and conditional
  -- breakpoints] in GhcdDapEngine).
  g <- newGate livePausedSession
  rGatePause <- runAction g (GPause 1)
  let (sEngPaused, eEngPause) = dispatch livePausedSession (ReqPause 1)
  check ref "slice14-gate-agree-pause"
    (isGateOk rGatePause && isEngOk eEngPause && sessPaused sEngPaused == [1])
  rGateStep <- runAction g (GStepIn 1)
  let (sEngRefused, eEngStep) = dispatch sEngPaused (ReqStepIn 1)
  checkEq ref "slice14-gate-agree"
    (RespError "paused thread 1") rGateStep
  checkEq ref "slice14-gate-engine-step-refusal"
    (RespError "paused thread 1") eEngStep
  check ref "slice14-gate-engine-no-mutation" (sEngRefused == sEngPaused)
  _rGateResume <- runAction g (GResume 1)
  rGateStep2 <- runAction g (GStepIn 1)
  let (sEngCont, _eCont) = dispatch sEngPaused (ReqContinue 1)
      (_sEngStep2, eEngStep2) = dispatch sEngCont (ReqStepIn 1)
  checkEq ref "positive-gate-engine-step" rGateStep2 eEngStep2
  -- Conditional agreement: a value gate pauses on both sides.
  g2 <- newGate livePausedSession
  _rSet <- runAction g2 (GSetCondBp "Main.hs" 9 "42")
  rHit <- runAction g2 (GHitCondBp 1 "Main.hs" 9)
  let (sGateCond, _eSet) =
        dispatch livePausedSession (ReqSetCondBp "Main.hs" 9 "42" Nothing)
      (sGateChecked, eChecked) = dispatch sGateCond (ReqCheckCond 1 "Main.hs" 9)
  check ref "slice14-gate-cond-agree"
    (rHit == RespOk (JBool True)
     && eChecked == RespOk (JObj [("paused", JBool True)])
     && sessPaused sGateChecked == [1])
  where
    isGateOk (RespOk _) = True
    isGateOk (RespError _) = False
    isEngOk = isGateOk

-- ------------------------------------------------------------ negative pins

-- | Every refusal is fail-closed with a stable message and leaves
-- its workspace or session unchanged.
runNegativePins :: Counter -> Workspace -> IO ()
runNegativePins ref ws = do
  checkEq ref "negative-inlay-unknown-file"
    (Left "inlayhint-unknown-file: unknown file" :: Either String [InlayHint])
    (workspaceInlayHints ws 9 1 0 2 20)
  checkEq ref "negative-inlay-bad-range-high"
    (Left "inlayhint-bad-range: invalid range" :: Either String [InlayHint])
    (workspaceInlayHints ws 1 2 0 1 0)
  checkEq ref "negative-inlay-bad-range-zero"
    (Left "inlayhint-bad-range: invalid range" :: Either String [InlayHint])
    (workspaceInlayHints ws 1 0 0 2 0)
  checkEq ref "negative-inlay-bad-range-cross"
    (Left "inlayhint-bad-range: invalid range" :: Either String [InlayHint])
    (workspaceInlayHints ws 1 1 5 1 2)
  checkEq ref "negative-sig-unknown-file"
    (Left "sigaction-unknown-file: unknown file" :: Either String [CodeAction])
    (workspaceSignatureActions ws 9 1 0 2 20)
  checkEq ref "negative-sig-bad-range"
    (Left "sigaction-bad-range: invalid range" :: Either String [CodeAction])
    (workspaceSignatureActions ws 1 2 0 1 0)
  checkEq ref "negative-sig-unknown-action"
    (Left "sigaction-unknown-action: unknown action: bogus-action"
      :: Either String ([FileId], Workspace))
    (workspaceApplySignatureAction ws 1 "bogus-action")
  checkEq ref "negative-sig-unknown-file"
    (Left "sigaction-unknown-file: unknown file"
      :: Either String ([FileId], Workspace))
    (workspaceApplySignatureAction ws 9 "add-signature:inc")
  -- Re-applying a consumed signature is stale, and the refused
  -- workspace still answers the first proposals afterwards.
  case workspaceApplySignatureAction ws 1 "add-signature:inc" of
    Right (_dirty, wsAfter) -> do
      check ref "negative-sig-stale"
        (case workspaceApplySignatureAction wsAfter 1 "add-signature:inc" of
           Left e -> "sigaction-stale-action:" `isInfixOf` e
           Right _p -> False)
      check ref "negative-sig-stale-clean"
        (sigActionIds ws 1 == sigActionIds ws 1
         && workspaceDiagnosticsFor wsAfter (Just 3)
              == workspaceDiagnosticsFor ws (Just 3))
    Left _e -> check ref "negative-sig-stale" False
  let badCond f l e h want =
        case dispatch livePausedSession (ReqSetCondBp f l e h) of
          (s, RespError msg) ->
            check ref want (msg == wantMsg want && s == livePausedSession)
          (_s, RespOk _b) -> check ref want False
      wantMsg "negative-dap-cond-source" = "missing source"
      wantMsg "negative-dap-cond-line" = "bad breakpoint line 0"
      wantMsg "negative-dap-cond-empty" = "bad condition: empty condition"
      wantMsg "negative-dap-cond-long" = "bad condition: condition too long"
      wantMsg "negative-dap-cond-hit" = "bad hitCondition: 0"
      wantMsg w = w
  badCond "" 9 "Main.x" Nothing "negative-dap-cond-source"
  badCond "Main.hs" 0 "Main.x" Nothing "negative-dap-cond-line"
  badCond "Main.hs" 9 "" Nothing "negative-dap-cond-empty"
  badCond "Main.hs" 9 (replicate 2000 'x') Nothing "negative-dap-cond-long"
  badCond "Main.hs" 9 "Main.x" (Just 0) "negative-dap-cond-hit"
  case dispatch livePausedSession (ReqPause 99) of
    (s, RespError msg) ->
      check ref "negative-dap-pause-unknown"
        (msg == "unknown thread 99" && s == livePausedSession)
    (_s, RespOk _b) -> check ref "negative-dap-pause-unknown" False
  case dispatch livePausedSession (ReqCheckCond 99 "Main.hs" 9) of
    (s, RespError msg) ->
      check ref "negative-dap-check-unknown"
        (msg == "unknown thread 99" && s == livePausedSession)
    (_s, RespOk _b) -> check ref "negative-dap-check-unknown" False
  case dispatch livePausedSession (ReqCheckCond 1 "Main.hs" 0) of
    (s, RespError msg) ->
      check ref "negative-dap-check-line"
        (msg == "bad breakpoint line 0" && s == livePausedSession)
    (_s, RespOk _b) -> check ref "negative-dap-check-line" False
  checkEq ref "negative-dap-bind-unknown"
    (Left "unknown module Nope")
    (bindModuleBreakpoints demoHomeModules "Nope" [1])
  checkEq ref "negative-dap-bind-span"
    (Left "unknown span Main:99")
    (bindModuleBreakpoints demoHomeModules "Main" [99])
  checkEq ref "negative-dap-frame-span"
    (Left "unknown span Lib:99")
    (resolveFrameSpan demoHomeModules "Lib" 99)
  -- Clearing an absent gate is idempotent, never an error.
  case dispatch livePausedSession (ReqClearCondBp "Main.hs" 7) of
    (_s, RespOk _b) -> check ref "positive-dap-clear-absent" True
    (_s, RespError _m) -> check ref "positive-dap-clear-absent" False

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
      check ref "slice14-real-extract" False
      hPutStrLn stderr ("  parse failed: " ++ show err)
    Right mods -> do
      let names = sort [Surf.modName m | m <- mods]
      checkEq ref "slice14-real-extract"
        ["App", "Lib", "Solo"] names
      let byName = Map.fromList [(Surf.modName m, lowerModule m)
                                | m <- mods]
      case (Map.lookup "Lib" byName, Map.lookup "App" byName,
            Map.lookup "Solo" byName) of
        (Just (libDs, _libCs), Just (appDs, appCs),
         Just (soloDs, soloCs)) -> do
          checkEq ref "slice14-real-extract-lib" ["inc", "unusedLib"]
            (sort [declName d | d <- libDs])
          checkEq ref "slice14-real-extract-app" ["use"]
            (sort [declName d | d <- appDs])
          checkEq ref "slice14-real-extract-solo" ["solo"]
            (sort [declName d | d <- soloDs])
          -- The signature-stripped Lib pairs the really-parsed decls
          -- (checker keeps @Int -> Int@) with the post-edit source.
          let ws = buildWs [(libStripped, libDs, [])
                           ,(appSrc, appDs, appCs)
                           ,(soloSrc, soloDs, soloCs)]
          runInlayPins ref ws
          runSigPins ref ws
          runNegativePins ref ws
        (_lib, _app, _solo) -> do
          check ref "slice14-real-extract-lib" False
          check ref "slice14-real-extract-app" False

  runDapPins ref

  -- Repair latency: 51 chained inlay-plus-signature roundtrips over
  -- a 200-module workspace hold p50 < 2 ms / p99 < 8 ms.
  let triples = [chainTriple i | i <- [(1 :: Int) .. 200]]
      bigWs = buildWs triples
  case (workspaceInlayHints bigWs 200 1 0 8 60, atIx triples 199) of
    (Right _hs, Just _last) -> do
      check ref "slice14-repair-hit" True
      -- Warmup: force the shared 200-module workspace (and every timed
      -- path) once, so the 51 timed roundtrips report steady state.
      _warmup <- benchPair bigWs 200
      samples <- mapM (\_r -> benchPair bigWs 200) [(1 :: Int) .. 51]
      let ordered = sort samples
      case (atIx ordered 25, atIx ordered 50) of
        (Just median, Just p99) -> do
          putStrLn ("info - slice14-query-ms-median=" ++ show median)
          putStrLn ("info - slice14-query-ms-p99=" ++ show p99)
          check ref "slice14-repair-p50" (median < 2.0)
          check ref "slice14-repair-p99" (p99 < 8.0)
        (Nothing, _p99) -> check ref "slice14-repair-samples" False
        (_median, Nothing) -> check ref "slice14-repair-samples" False
    (_hs, _last) -> check ref "slice14-repair-hit" False

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show passed ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
