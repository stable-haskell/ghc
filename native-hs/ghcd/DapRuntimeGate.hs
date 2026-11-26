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
  , runScript
  , gateDigest
  , sessionDigest
  , gateThreads
  , shadowWatch
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Data.List (sort)
import GhcdDapEngine (DapRequest (..), DapResponse (..), ModelFiber (..),
                      Session, ThreadId, dispatch, sessBreakpoints,
                      sessGotTrapped, sessHeap, sessThreads)
import GhcdDapJson (Json (..))

-- Note [Gate pause protocol]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pause set lives beside the session: 'GPause' inserts a thread id
-- (idempotently), 'GResume' removes it, and every stepping action
-- ('GStepIn', 'GNext', 'GStepOut', 'GStepDemand') on a paused thread
-- refuses with a stable @"paused thread N"@ error without touching the
-- session or the journal. A step and a pause racing on the same thread
-- therefore resolve to exactly one of two linearizable outcomes (step
-- applied before the pause landed, or clean refusal), never to a torn
-- state. See Note [DAP stepping semantics] in GhcdDapEngine.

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

-- | A debug session behind a writer lock plus the pause set.
-- See Note [Gate pause protocol].
data Gate = Gate
  { gateSession :: !(MVar Session)
  , gatePaused :: !(MVar [ThreadId])
  }

-- | Every operation the litmus schedules across debugger threads.
-- 'GEvalShadow' is observationally pure (See Note [Shadow evaluation]);
-- all other constructors go through the writer lock.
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
  | GVariables Int
  deriving (Eq, Show)

-- | Shadow classification of one watch evaluation.
-- See Note [Shadow evaluation].
data ShadowEval
  = ShadowThunk
  | ShadowEffectFence
  | ShadowValue
  | ShadowUnknown
  deriving (Eq, Show)

-- | A gate over a fresh copy of the given session with nothing paused.
newGate :: Session -> IO Gate
newGate s = do
  ms <- newMVar s
  mp <- newMVar []
  return (Gate ms mp)

-- | True when the thread is currently paused.
-- See Note [Gate pause protocol].
isPaused :: Gate -> ThreadId -> IO Bool
isPaused g tid = do
  paused <- readMVar (gatePaused g)
  return (tid `elem` paused)

-- | Run one action through the gate.
runAction :: Gate -> GateAction -> IO DapResponse
runAction g act = case act of
  GPause tid ->
    modifyMVar (gatePaused g) (\p ->
      return (if tid `elem` p then p else tid : p, RespOk (JBool True)))
  GResume tid ->
    modifyMVar (gatePaused g) (\p ->
      return (filter (/= tid) p, RespOk (JBool True)))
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
  GVariables ref -> do
    s <- readMVar (gateSession g)
    let (_, resp) = dispatch s (ReqVariables ref)
    return resp

-- | A stepping action refuses deterministically on a paused thread and
-- otherwise dispatches under the writer lock.
-- See Note [Gate pause protocol].
runStep :: Gate -> ThreadId -> DapRequest -> IO DapResponse
runStep g tid req = do
  paused <- isPaused g tid
  if paused
    then return (RespError ("paused thread " ++ show tid))
    else modifyMVar (gateSession g) (\s -> return (dispatch s req))

-- | Run a whole script through one gate in order.
runScript :: Gate -> [GateAction] -> IO [DapResponse]
runScript g acts = case acts of
  [] -> return []
  (a : rest) -> do
    r <- runAction g a
    rs <- runScript g rest
    return (r : rs)

-- | Canonical digest of the live gate: sorted thread summaries, sorted
-- breakpoints, sorted trapped slots and the sorted pause set.
gateDigest :: Gate -> IO String
gateDigest g = do
  s <- readMVar (gateSession g)
  p <- readMVar (gatePaused g)
  return (sessionDigestOf s ++ " paused=" ++ show (sort p))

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
-- mutates it), breakpoints and trapped slots sorted.
sessionDigestOf :: Session -> String
sessionDigestOf s =
  "threads=" ++ show (sort [(tid, length (fiberFrames f)) | (tid, f) <- sessThreads s])
  ++ " heap=" ++ show (sessHeap s)
  ++ " bps=" ++ show (sort (sessBreakpoints s))
  ++ " trapped=" ++ show (sort (sessGotTrapped s))

-- | Live thread depths canonicalized by caller: @(threadId, depth)@.
gateThreads :: Gate -> IO [(ThreadId, Int)]
gateThreads g = do
  s <- readMVar (gateSession g)
  return [(tid, length (fiberFrames f)) | (tid, f) <- sessThreads s]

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
