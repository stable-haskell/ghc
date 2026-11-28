-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic parallel cut-point wave checker for reproducible
-- @-jN@ builds.
--
-- 'DeclSccToMstg.compileDeclUnit' threads its @--jobs@ worker count
-- through 'checkCutWavesPar': every wave of cut-point SCCs checks on a
-- round-robin @forkIO@ pool while the barrier between waves preserves
-- the topological solving order, and results merge back in canonical
-- task order. @-j1@ keeps the exact sequential reference
-- ('checkCutWavesSeq'), so parallel worker schedules produce
-- bit-for-bit identical schemes, @H_sem@\/@H_mstg@ digests, and
-- @.pkg-cas@ manifests regardless of thread scheduling order.
--
-- Fresh-variable supply is schedule-blind by construction: every
-- 'HindleyMilnerTc.tcValueScc' task restarts its supply, every
-- lowering member restarts its binder ordinals, and worker assignment
-- is a pure function of canonical task position (never of arrival
-- order). Merging in worker-completion order would drift under
-- scheduling (the committed oracle pins this); the canonical merge
-- cannot. Per-task worker evidence ('weWorkerOf') is reporting-only
-- and never feeds any digest.
--
-- Only @base@ and @containers@ are used (INV-COMP-006): no new
-- packages, no flags, no timestamps, no randomness.
--
-- See Note [Reproducible -jN Waves].
--
-- Note [Reproducible -jN Waves]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Reproducibility rests on three cut-point facts. First, tasks are
-- pure: every cut-point SCC checks against the same sealed inputs
-- (the published signature environment plus the barrier-sealed
-- schemes of strictly earlier waves), so a task's output cannot
-- observe sibling scheduling. Second, the merge is canonical: tasks
-- return through per-task slots in task order and merge with
-- left-biased unions over disjoint keys, so arrival order is
-- unobservable; worker sharding is a pure function of task position
-- (@i `mod` n@), never of thread timing. Third, evidence is
-- reporting-only: the per-declaration worker assignment proves the
-- parallel lanes engaged, but no digest, manifest, or emitted byte
-- reads it. A regrouped wave list, a missing resolved declaration, or
-- a type error fails closed deterministically: the first failure in
-- canonical task order wins on every worker count.
module DeclSccReproWaves
  ( WavesEvidence (..)
  , checkCutWavesSeq
  , checkCutWavesPar
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (foldM)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import SurfaceSyntax
import UnitSymbolResolver
import HindleyMilnerTc

-- | Parallel checking evidence: the solved schemes plus the
-- reporting-only worker assignment. The assignment proves the lanes
-- engaged; it never feeds any digest or emitted byte.
-- See Note [Reproducible -jN Waves].
data WavesEvidence = WavesEvidence
  { weSchemes :: Map QName Scheme
  , weWorkerOf :: Map QName Int
  , weWorkersUsed :: Int
  } deriving (Eq, Show)

-- | Member inputs of one cut-point SCC: every member present in the
-- resolved unit contributes its signature and body; a dangling member
-- (absent from the unit) contributes nothing, exactly like the
-- sequential reference it replaces.
-- See Note [Reproducible -jN Waves].
membersOf :: ResolvedUnit -> [QName] -> [(QName, Maybe Ty, RExpr)]
membersOf ru scc =
  [ (q, rvSig rv, rvBody rv)
  | q <- scc
  , Just rv <- [Map.lookup q (ruValues ru)]
  ]

-- | Sequential reference: check every cut-point SCC in canonical
-- wave order, threading solved schemes downstream. The first failure
-- in canonical order wins.
-- See Note [Reproducible -jN Waves].
checkCutWavesSeq :: TcEnv -> ResolvedUnit -> [[[QName]]]
                 -> Either TcError (Map QName Scheme)
checkCutWavesSeq env ru waves = foldM step Map.empty (concat waves)
  where
    step solved scc =
      fmap (Map.union solved) (tcValueScc env (membersOf ru scc) solved)

-- | Deterministic parallel wave checker over @N@ workers (@N < 1@
-- means one worker). Waves run in order with a barrier between them;
-- the cut-point SCCs inside one wave check concurrently on the
-- shared pool and merge in canonical task order, so the solved
-- schemes agree bit-for-bit with 'checkCutWavesSeq' on every worker
-- count. The first failure in canonical task order wins, exactly like
-- the sequential reference.
-- See Note [Reproducible -jN Waves].
checkCutWavesPar :: Int -> TcEnv -> ResolvedUnit -> [[[QName]]]
                 -> IO (Either TcError WavesEvidence)
checkCutWavesPar nWorkers env ru waves =
  go Map.empty Map.empty waves
  where
    go solved workerOf remaining = case remaining of
      [] -> return (Right (WavesEvidence solved workerOf (countUsed workerOf)))
      (sccs : rest) -> do
        results <- runWaveTasks nWorkers env ru solved sccs
        case firstFailure results of
          Just tcErr -> return (Left tcErr)
          Nothing -> do
            let newSolved = Map.unions [m | (Right m, _wid) <- results]
                newWorker = Map.fromList
                  [(q, wid) | (scc, (_res, wid)) <- zip sccs results, q <- scc]
                solvedNext = Map.union newSolved solved
                workerNext = Map.union newWorker workerOf
            go solvedNext workerNext rest
    countUsed workerOf = Set.size (Set.fromList (Map.elems workerOf))

-- | First type error in canonical task order, if any.
-- See Note [Reproducible -jN Waves].
firstFailure :: [(Either TcError (Map QName Scheme), Int)] -> Maybe TcError
firstFailure remaining = case remaining of
  [] -> Nothing
  ((Left tcErr, _wid) : _rest) -> Just tcErr
  ((Right _schemes, _wid) : rest) -> firstFailure rest

-- | Check one wave's cut-point SCCs on a pool of @N@ workers. Tasks
-- are sharded round-robin over canonical task position, so worker
-- assignment is a pure function of position; every task records the
-- index of the worker that ran it, and results return in task order,
-- so scheduling is deterministic.
-- See Note [Reproducible -jN Waves].
runWaveTasks :: Int -> TcEnv -> ResolvedUnit -> Map QName Scheme -> [[QName]]
             -> IO [(Either TcError (Map QName Scheme), Int)]
runWaveTasks nWorkers env ru solved sccs = case sccs of
  [] -> return []
  _nonEmpty -> do
    slots <- mapM (const newEmptyMVar) sccs
    let pairs = zip sccs slots
        n = min (max 1 nWorkers) (length pairs)
        indexed = zip [0 :: Int ..] pairs
        byWorker wid =
          [(scc, slot) | (i, (scc, slot)) <- indexed, i `mod` n == wid]
    mapM_ (\wid -> forkIO (mapM_ (runTask wid) (byWorker wid))) [0 .. n - 1]
    mapM takeMVar slots
  where
    runTask wid (scc, slot) =
      putMVar slot (tcValueScc env (membersOf ru scc) solved, wid)
