-- SPDX-License-Identifier: Apache-2.0
-- | MVar-guarded runtime gate over the model debug session, plus the
-- transactional shadow-evaluation context.
--
-- The gate serialises every mutating debug operation (pause, resume,
-- step, breakpoint, force-in-place evaluation) through one 'MVar'
-- 'Session', so interleaved debugger threads observe a linearizable
-- sequence of model states. Pausing is tracked in a second 'MVar':
-- stepping a paused thread is a deterministic refusal, never a race
-- (See Note [Gate pause protocol]). 'ShadowEvalContext' evaluation
-- ('shadowWatch', 'GEvalShadow') peeks without forcing: it runs the
-- engine on a snapshot and discards the resulting session, so even an
-- effectful watch (which raw 'dispatch' would log) leaves the gate
-- state untouched (See Note [Shadow evaluation]).
module DapRuntimeGate
  ( Gate
  , GateAction (..)
  , ShadowEval (..)
  , newGate
  , runAction
  , runAttach
  , runSetBpAt
  , runScript
  , gateDigest
  , sessionDigest
  , gateThreads
  , gateWaitReason
  , gatePausedThreads
  , isGateThreadPaused
  , shadowWatch
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar, withMVar)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import GhcdDapEngine (DapRequest (..), DapResponse (..), ModelFiber (..),
                      Session, ThreadId, WaitReason, attachAtGeneration, atSafePointIn, dapUtf8ByteLength, dispatch,
                      sourceRefusal,
                      waitReasonOf,
                      maxBpLine, maxCondLen,
                      sessBreakpoints, sessEffects, sessExcFilters, sessGotTrapped,
                      sessHeap, sessLogpoints, sessPaused, sessThreads,
                      sessWatchpoints, setBreakpointsAtGeneration,
                      validateThreadId)
import GhcdDapJson (Json (..))

-- Note [Gate pause protocol]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pause set lives beside the session: 'GPause' inserts a thread id
-- (idempotently, only for a valid 1-based id naming a live thread;
-- unknown ids refuse @unknown thread N@ with the pause set untouched,
-- checked under the pause lock so the validation and the landing are
-- atomic), 'GResume' removes it under the same lock (unknown or
-- invalid ids refuse @unknown thread N@ with the pause set untouched;
-- a live but unpaused thread resumes idempotently),
-- and every stepping action
-- ('GStepIn', 'GNext', 'GStepOut', 'GStepDemand') on a paused thread
-- refuses with a stable @"paused thread N"@ error without touching the
-- session or the journal. A step and a pause racing on the same thread
-- therefore resolve to exactly one of two linearizable outcomes (step
-- applied before the pause landed, or clean refusal), never to a torn
-- state: 'runStep' holds the pause 'MVar' (via 'withMVar') across the
-- session-lock dispatch, so the paused check and the step itself are
-- atomic with respect to 'GPause' landing (lock order pause, then
-- session; no action takes them in the reverse order). A bare
-- check-then-dispatch across the two 'MVar's would leave a window in
-- which a pause lands yet the step still applies.
-- See Note [DAP stepping semantics] in GhcdDapEngine.

-- Note [Shadow evaluation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- 'shadowWatch' evaluates a watch expression against a session snapshot
-- and classifies the response ('ShadowThunk', 'ShadowEffectFence',
-- 'ShadowValue', 'ShadowUnknown') without forcing any model thunk and
-- without writing the resulting session back: an effectful watch, which
-- raw 'dispatch' would append to the session effects log, is observed
-- and discarded. 'GEvalShadow' lifts this through the gate ('readMVar'
-- only, no writer lock), so concurrent shadow watches never perturb
-- mutating operations; 'GEvalForce' is the in-place counterpart and goes
-- through the writer lock. See Note [DAP variable references] in
-- GhcdDapEngine for the peek-without-forcing renderer underneath.

-- Note [Conditional pause]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Conditional breakpoints decouple the armed location from the pause
-- decision: 'GSetCondBp' records a watch expression per @(file, line)*;
-- 'GHitCondBp' evaluates it with 'shadowWatch' (peek without forcing,
-- See Note [Shadow evaluation]) and pauses the thread exactly when the
-- watch classifies as a plain value ('ShadowValue'). Thunks, effect
-- fences and unresolvable watches never pause, and a hit on a location
-- with no recorded condition reports @False@ without touching the pause
-- set. 'GPauseCond' is the ad-hoc single-shot form with the same value
-- rule. Every outcome is a deterministic 'DapResponse' ('RespOk' carrying
-- the pause decision, never an error for a well-formed probe), so racy
-- pausers and steppers still resolve to linearizable pause/no-pause
-- outcomes under the pause protocol (See Note [Gate pause protocol]).
-- A hit evaluated off a safe point (catch/blocked/empty/corrupt stack,
-- See Note [HsXStack explicit frame inspection] in GhcdDapEngine)
-- never pauses; 'GHsXStack' inspects that stack read-only. The same
-- safe-point rule gates 'pauseWhenValue' (and, in the engine,
-- 'ReqEvaluate' itself, See Note [Shadow watch safe points] in
-- GhcdDapEngine), so unwinding 'HsXStack' via step-out re-gates both
-- watches and conditional pauses to the new top frame.
--
-- See Note [Conditional pause] at 'Gate', 'GateAction', 'runAction' and
-- 'pauseWhenValue'.

-- | A debug session behind a writer lock plus the pause set and the
-- conditional-breakpoint table.
-- See Note [Gate pause protocol] and See Note [Conditional pause].
data Gate = Gate
  { gateSession :: !(MVar Session)
  , gatePaused :: !(MVar [ThreadId])
  , gateConds :: !(MVar (Map.Map (String, Int) String))
  }

-- | Every operation the litmus schedules across debugger threads.
-- 'GEvalShadow' is observationally pure (See Note [Shadow evaluation]);
-- the Slice 4 inspection constructors ('GInspectPaused', 'GTsoState',
-- 'GCostTrace') are likewise read-only snapshots (See Note [Paused TSO
-- inspection] in GhcdDapEngine); stepping and force-evaluation
-- constructors go through the writer lock.
-- See Note [Conditional pause] for the conditional constructors.
data GateAction
  = GStepIn ThreadId
  | GNext ThreadId
  | GStepOut ThreadId
  | GStepDemand ThreadId
  | GStepBack
  | GEvalShadow ThreadId String
  | GEvalForce ThreadId String
  | GPause ThreadId
  | GResume ThreadId
  | GSetBp String [Int]
  | GToggleBp Int
  | GStackTrace ThreadId
  | GHsXStack ThreadId
  | GVariables Int
  | GThreads
  | GScopes ThreadId Int
  | GInspectPaused ThreadId
  | GTsoState ThreadId
  | GCostTrace ThreadId
  | GSetCondBp String Int String
  | GClearCondBp String Int
  | GHitCondBp ThreadId String Int
  | GPauseCond ThreadId String
  | GSetExceptionBreakpoints [String] [(String, String)]
  | GDataBreakpointInfo Int
  | GSetDataBreakpoints [(Int, String)]
  | GSetLogpoint String Int String String String
  | GRenameSymbol String String
  | GHotSwapDiff Int [(String, String, Int, Int)] [(String, String, Int, Int)]
  deriving (Eq, Show)

-- | Shadow classification of one watch evaluation.
-- See Note [Shadow evaluation].
data ShadowEval
  = ShadowThunk
  | ShadowEffectFence
  | ShadowValue
  | ShadowUnknown
  deriving (Eq, Show)

-- | A gate over a fresh copy of the given session with nothing paused
-- and no conditional breakpoints.
newGate :: Session -> IO Gate
newGate s = do
  ms <- newMVar s
  mp <- newMVar []
  mc <- newMVar Map.empty
  return (Gate ms mp mc)

-- | Run one action through the gate.
runAction :: Gate -> GateAction -> IO DapResponse
runAction g act = case act of
  GPause tid -> case validateThreadId tid of
    Left msg -> return (RespError msg)
    Right _valid -> modifyMVar (gatePaused g) (\p -> do
      s <- readMVar (gateSession g)
      return (case lookup tid (sessThreads s) of
        Nothing -> (p, RespError ("unknown thread " ++ show tid))
        Just _live ->
          ( if tid `elem` p then p else tid : p, RespOk (JBool True) )))
  GResume tid -> case validateThreadId tid of
    Left msg -> return (RespError msg)
    Right _valid -> modifyMVar (gatePaused g) (\p -> do
      s <- readMVar (gateSession g)
      return (case lookup tid (sessThreads s) of
        Nothing -> (p, RespError ("unknown thread " ++ show tid))
        Just _live ->
          (filter (/= tid) p, RespOk (JBool True))))
  GStepIn tid -> runStep g tid (ReqStepIn tid)
  GNext tid -> runStep g tid (ReqNext tid)
  GStepOut tid -> runStep g tid (ReqStepOut tid)
  GStepDemand tid -> runStep g tid (ReqStepDemand tid)
  GStepBack ->
    modifyMVar (gateSession g) (\s -> return (dispatch s ReqStepBack))
  GEvalShadow tid expr -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqEvaluate tid expr False)
    return resp
  GEvalForce tid expr ->
    modifyMVar (gateSession g) (\s -> return (dispatch s (ReqEvaluate tid expr True)))
  GSetBp file ls ->
    modifyMVar (gateSession g) (\s -> return (dispatch s (ReqSetBreakpoints file ls)))
  GToggleBp rawId ->
    modifyMVar (gateSession g) (\s -> return (dispatch s (ReqToggleBp rawId)))
  GStackTrace tid -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqStackTrace tid)
    return resp
  -- | Explicit HsXStack frame inspection: read-only snapshot via
  -- 'readMVar' only (no writer lock, so it never blocks a stepper),
  -- delegating to 'ReqHsXStack' / 'stepSafePoint' in the engine.
  -- See Note [HsXStack explicit frame inspection] in GhcdDapEngine.
  GHsXStack tid -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqHsXStack tid)
    return resp
  GVariables ref -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqVariables ref)
    return resp
  -- | Enumerate every live fiber through the engine, read-only.
  -- See Note [Concurrent thread enumeration and stopped inspection]
  -- in GhcdDapEngine.
  GThreads -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s ReqThreads
    return resp
  -- | Publish scopes only for a fiber stopped at a safe point; the
  -- engine refusal propagates verbatim. See Note [Concurrent thread
  -- enumeration and stopped inspection] in GhcdDapEngine.
  GScopes tid frameId -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqScopes tid frameId)
    return resp
  GInspectPaused tid -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqInspectPaused tid)
    return resp
  GTsoState tid -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqTsoState tid)
    return resp
  GCostTrace tid -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqCostTrace tid)
    return resp
  GSetCondBp file line expr -> case condInsertError file line expr of
    Just msg -> return (RespError msg)
    Nothing ->
      modifyMVar (gateConds g)
        (\m -> return (Map.insert (file, line) expr m, RespOk (JBool True)))
  GClearCondBp file line -> case condClearError file line of
    Just msg -> return (RespError msg)
    Nothing ->
      modifyMVar (gateConds g)
        (\m -> return (Map.delete (file, line) m, RespOk (JBool True)))
  GHitCondBp tid file line ->
    case sourceRefusal file of
      Just msg -> return (RespError msg)
      Nothing ->
        if line < 1 || line > maxBpLine
          then return (RespError ("bad breakpoint line " ++ show line))
          else do
            s <- readMVar (gateSession g)
            case lookup tid (sessThreads s) of
              Nothing -> return (RespError ("unknown thread " ++ show tid))
              Just live
                | not (atSafePointIn s tid live) ->
                    return (RespOk (JBool False))
                | otherwise -> do
                    m <- readMVar (gateConds g)
                    case Map.lookup (file, line) m of
                      Nothing -> return (RespOk (JBool False))
                      Just expr -> pauseWhenValue g tid expr
  GPauseCond tid expr -> pauseWhenValue g tid expr
  -- | Slice 17 debug operations delegate to 'dispatch' on the live
  -- session, so engine and gate agree verbatim on every refusal.
  -- See Note [Slice 17 exception filters, watchpoints and logpoints]
  -- in GhcdDapEngine.
  GSetExceptionBreakpoints filters opts ->
    modifyMVar (gateSession g)
      (\s -> return (dispatch s (ReqSetExceptionBreakpoints filters opts)))
  GDataBreakpointInfo ref -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqDataBreakpointInfo ref)
    return resp
  GSetDataBreakpoints pairs ->
    modifyMVar (gateSession g)
      (\s -> return (dispatch s (ReqSetDataBreakpoints pairs)))
  GSetLogpoint file line msg cond hit ->
    modifyMVar (gateSession g)
      (\s -> return (dispatch s (ReqSetLogpoint file line msg cond hit)))
  -- | Slice 18 rename preview and hot-swap diff are observationally
  -- pure ('readMVar' only, no writer lock): concurrent previews never
  -- perturb mutating operations. See Note [Shadow evaluation] and
  -- Note [Slice 18 rename preview and hot-swap epoch diff] in
  -- GhcdDapEngine.
  GRenameSymbol old new -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqRenameSymbol old new)
    return resp
  GHotSwapDiff known oldFns newFns -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqHotSwapDiff known oldFns newFns)
    return resp

-- | Pause the thread iff the watch expression classifies as a plain
-- value on a session snapshot (peek without forcing) at a heap-aware
-- safe point ('atSafePointIn', which subsumes the previous
-- @atSafePoint tid live && waitReasonOf s tid live == Nothing@
-- conjunction: a fiber at a
-- frame safe point is blocked exactly when 'waitRefusal' fires):
-- thunks, effect fences, unknown watches and any evaluation off a
-- suspended unsafe stack never pause. This is the same gate
-- 'ReqEvaluate' now uses in the engine (See Note [Shadow watch
-- heap-aware safe points] in GhcdDapEngine), so a conditional pause
-- and a shadow watch refuse on exactly the same waits.
-- See Note [Conditional pause] and Note [Shadow watch safe points]
-- in GhcdDapEngine.
pauseWhenValue :: Gate -> ThreadId -> String -> IO DapResponse
pauseWhenValue _g _tid expr
  | dapUtf8ByteLength expr > maxCondLen =
      return (RespError "bad condition: condition too long")
pauseWhenValue g tid expr = case validateThreadId tid of
  Left msg -> return (RespError msg)
  Right _valid -> do
    s <- readMVar (gateSession g)
    case lookup tid (sessThreads s) of
      Nothing -> return (RespError ("unknown thread " ++ show tid))
      Just live
        | atSafePointIn s tid live ->
            case shadowWatch s tid expr of
              (ShadowValue, _) ->
                modifyMVar (gatePaused g) (\p ->
                  return (if tid `elem` p then p else tid : p, RespOk (JBool True)))
              (ShadowThunk, _) -> return (RespOk (JBool False))
              (ShadowEffectFence, _) -> return (RespOk (JBool False))
              (ShadowUnknown, _) -> return (RespOk (JBool False))
        | otherwise -> return (RespOk (JBool False))

-- | A stepping action refuses deterministically on a paused thread and
-- otherwise dispatches under the writer lock. Both pause sets are
-- consulted: the scheduler-side set ('GPause') and the wire-side set
-- ('ReqPause' in 'GhcdDapEngine.dispatch'), so a thread parked over
-- the wire cannot be stepped through the gate (and vice versa), and
-- every refusal journals nothing.
-- See Note [Gate pause protocol] and Note [DAP wire limits] (in
-- GhcdDapEngine).
runStep :: Gate -> ThreadId -> DapRequest -> IO DapResponse
runStep g tid req = withMVar (gatePaused g) (\p ->
  if tid `elem` p
    then return (RespError ("paused thread " ++ show tid))
    else modifyMVar (gateSession g) (\s ->
      if tid `elem` sessPaused s
        then return (s, RespError ("paused thread " ++ show tid))
        else return (dispatch s req)))

-- | Fail-closed validation for 'GSetCondBp', mirroring 'ReqSetCondBp'
-- in GhcdDapEngine: empty sources, out-of-range lines and empty or
-- over-long conditions refuse with the gate's conditional table
-- untouched. See Note [Conditional pause] and Note [DAP wire limits]
-- (in GhcdDapEngine).
condInsertError :: String -> Int -> String -> Maybe String
condInsertError file line expr
  | Just srcMsg <- sourceRefusal file = Just srcMsg
  | line < 1 || line > maxBpLine =
      Just ("bad breakpoint line " ++ show line)
  | null expr = Just "bad condition: empty condition"
  | dapUtf8ByteLength expr > maxCondLen = Just "bad condition: condition too long"
  | otherwise = Nothing

-- | Fail-closed validation for 'GClearCondBp', mirroring
-- 'ReqClearCondBp' in GhcdDapEngine. See Note [Conditional pause]
-- and Note [DAP wire limits] (in GhcdDapEngine).
condClearError :: String -> Int -> Maybe String
condClearError file line
  | Just srcMsg <- sourceRefusal file = Just srcMsg
  | line < 1 || line > maxBpLine =
      Just ("bad breakpoint line " ++ show line)
  | otherwise = Nothing

-- | Attach (launch/park the live fiber) through the writer lock, only
-- at the caller's pinned generation. Delegates to
-- 'attachAtGeneration', so the gate agrees verbatim with the engine
-- on every refusal. See Note [DAP epoch-pinned attach and
-- breakpoints] in GhcdDapEngine.
runAttach :: Gate -> Int -> IO DapResponse
runAttach g known =
  modifyMVar (gateSession g) (\s -> return (attachAtGeneration s known))

-- | Install one breakpoint list through the writer lock, only at the
-- caller's pinned generation. Delegates to
-- 'setBreakpointsAtGeneration', so the gate agrees verbatim with the
-- engine on every refusal. See Note [DAP epoch-pinned attach and
-- breakpoints] in GhcdDapEngine.
runSetBpAt :: Gate -> String -> [Int] -> Int -> IO DapResponse
runSetBpAt g file ls known =
  modifyMVar (gateSession g)
    (\s -> return (setBreakpointsAtGeneration s file ls known))

-- | Run a whole script through one gate in order.
runScript :: Gate -> [GateAction] -> IO [DapResponse]
runScript g acts = case acts of
  [] -> return []
  (a : rest) -> do
    r <- runAction g a
    rs <- runScript g rest
    return (r : rs)

-- | Canonical digest of the live gate: sorted thread summaries, sorted
-- breakpoints, sorted trapped slots, the sorted pause set and the
-- sorted conditional-breakpoint table.
gateDigest :: Gate -> IO String
gateDigest g = do
  s <- readMVar (gateSession g)
  p <- readMVar (gatePaused g)
  c <- readMVar (gateConds g)
  return (sessionDigestOf s ++ " paused=" ++ show (sort p)
          ++ " conds=" ++ show (sort (Map.toList c)))

-- | Canonical digest of threads plus heap (no breakpoints, traps or
-- pause set): the shadow-evaluation purity probe compares this across
-- a shadow watch (See Note [Shadow evaluation]).
sessionDigest :: Gate -> IO String
sessionDigest g = do
  s <- readMVar (gateSession g)
  return (sessionDigestOf s)

-- | Pure digest of one session snapshot: thread depths canonicalized by
-- thread id (concurrent updates prepend, so raw order is
-- schedule-dependent), heap rendered as constructed (no dispatch path
-- mutates it), breakpoints and trapped slots sorted, and the effects
-- log in order so a shadow watch that wrongly wrote its engine session
-- back (effect fence logged) changes the digest observably.
-- See Note [Shadow evaluation] and Note [Shadow watch safe points]
-- in GhcdDapEngine.
sessionDigestOf :: Session -> String
sessionDigestOf s =
  "threads=" ++ show (sort [(tid, length (fiberFrames f)) | (tid, f) <- sessThreads s])
  ++ " heap=" ++ show (sessHeap s)
  ++ " bps=" ++ show (sort (sessBreakpoints s))
  ++ " trapped=" ++ show (sort (sessGotTrapped s))
  ++ " exc=" ++ show (sort (sessExcFilters s))
  ++ " watch=" ++ show (sort (sessWatchpoints s))
  ++ " logpoints=" ++ show (Map.toAscList (sessLogpoints s))
  ++ " effects=" ++ show (sessEffects s)

-- | Live thread depths in canonical thread-id order:
-- @(threadId, depth)@. See Note [Concurrent thread enumeration and
-- stopped inspection] in GhcdDapEngine.
gateThreads :: Gate -> IO [(ThreadId, Int)]
gateThreads g = do
  s <- readMVar (gateSession g)
  return (sort [(tid, length (fiberFrames f)) | (tid, f) <- sessThreads s])

-- | Read-only blocked-wait surface for one gated thread ('Nothing'
-- for runnable and unknown threads alike): a snapshot read only, so
-- surfacing a wait never suspends a host thread and never blocks a
-- stepper. See Note [DAP blocked fiber wait reasons] in GhcdDapEngine.
gateWaitReason :: Gate -> ThreadId -> IO (Maybe WaitReason)
gateWaitReason g tid = do
  s <- readMVar (gateSession g)
  return (case lookup tid (sessThreads s) of
    Nothing -> Nothing
    Just live -> waitReasonOf s tid live)

-- Note [Pause-set observation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'gatePausedThreads' and 'isGateThreadPaused' are the read-only
-- observation surface for the scheduler-side pause set: a 'readMVar'
-- snapshot (sorted for determinism), never the writer lock, so polls
-- neither block a stepper nor perturb a race. The snapshot is
-- linearized at the instant the pause 'MVar' is read; callers needing
-- an atomic pause-then-step must use 'runStep' (See Note [Gate pause
-- protocol]), not a poll-then-act sequence on these observers.
--
-- See Note [Pause-set observation] at 'gatePausedThreads' and
-- 'isGateThreadPaused'.

-- | Sorted snapshot of the scheduler-side pause set.
-- See Note [Pause-set observation].
gatePausedThreads :: Gate -> IO [ThreadId]
gatePausedThreads g = do
  p <- readMVar (gatePaused g)
  return (sort p)

-- | Whether the thread is in the scheduler-side pause set right now.
-- Unknown threads are simply not paused; use 'GPause' / 'GResume'
-- when the unknown-thread refusal itself is the signal.
-- See Note [Pause-set observation].
isGateThreadPaused :: Gate -> ThreadId -> IO Bool
isGateThreadPaused g tid = do
  p <- readMVar (gatePaused g)
  return (tid `elem` p)

-- | Shadow-classify one watch expression against a session snapshot:
-- the response plus its 'ShadowEval' class. Total: unknown threads and
-- unresolvable watches classify as 'ShadowUnknown'.
-- See Note [Shadow evaluation].
shadowWatch :: Session -> ThreadId -> String -> (ShadowEval, DapResponse)
shadowWatch s tid expr =
  let (_, resp) = dispatch s (ReqEvaluate tid expr False)
  in (classify resp, resp)
  where
    classify :: DapResponse -> ShadowEval
    classify (RespError _) = ShadowUnknown
    classify (RespOk j) = case fieldType j of
      Just "thunk" -> ShadowThunk
      Just "fence" -> ShadowEffectFence
      Just "value" -> ShadowValue
      Just "forced" -> ShadowValue
      Just _u1 -> ShadowUnknown
      Nothing -> ShadowUnknown
    fieldType :: Json -> Maybe String
    fieldType (JObj fields) = case [v | (k, JStr v) <- fields, k == "type"] of
      (t : _) -> Just t
      [] -> Nothing
    fieldType _ = Nothing
