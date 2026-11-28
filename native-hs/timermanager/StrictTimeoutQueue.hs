{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Strict timeout queue: PR #201 equivalent for
-- @GHC.Internal.Event.TimerManager@.
--
-- Pinned provenance: @libraries/ghc-internal/src/GHC/Internal/Event/TimerManager.hs@
-- (stable-haskell/ghc \@ 2c2ebfa, @$GHC_JVM_SRC@ in @nix develop@) and the
-- @GHC.Internal.Event.PSQ@ interface it is edited through
-- (@unsafeInsertNew@, @adjust@, @delete@, @atMost@, @minView@).
--
-- The defect: @editTimeouts@ stores @(q', wake)@ with a lazy @q'@
--
-- > f q = (q', wake) where q' = g q; wake = ...
--
-- so under rapid @registerTimeout@\/@updateTimeout@ churn the edited
-- queue is only ever forced to WHNF by @atomicModifyIORef'@. Every
-- @Q.adjust (const expTime)@ layer stays a suspended thunk and the queue
-- residency grows with the total number of updates instead of staying
-- O(live timers).
--
-- The fix (this module's 'SQueue'): a strict spine ('Data.Map.Strict')
-- plus a strict priority field, so each update evaluates the old chain
-- instead of suspending a new layer. 'LQueue' keeps the exact pre-fix
-- lazy shape ('Data.Map.Lazy', bang-free fields) as the failing-first
-- regression witness.
--
-- Note [PSQ minView]: the pinned queue finds its minimum at the PSQ
-- root in O(1) without forcing the whole queue. This model recovers the
-- same property by never interleaving a full-queue scan into the churn
-- loop: the residency probe performs register\/update edits only, and a
-- single 'lAtMost'\/'sAtMost' drain at the end (mirroring 'mkTimeout').
-- 'lMinPrio'\/'sMinPrio' are provided for the small-N model tests only.
module StrictTimeoutQueue
    ( Prio
    , Unique
    , expirationTime
    , LQueue
    , lEmpty
    , lInsertNew
    , lAdjust
    , lDelete
    , lAtMost
    , lMinPrio
    , lSize
    , SQueue
    , sEmpty
    , sInsertNew
    , sAdjust
    , sDelete
    , sAtMost
    , sMinPrio
    , sSize
    ) where

import qualified Data.Map.Lazy as LM
import qualified Data.Map.Strict as SM
import Data.Word (Word64)

-- | Expiry timestamp in nanoseconds, mirroring 'Q.Prio'.
type Prio = Word64

-- | Monotonic key supply, mirroring 'UniqueSource'\/'newUnique'.
type Unique = Int

-- | Mirrors @expirationTime@ in the pinned TimerManager: overflow clamps
-- to 'maxBound' (see the pinned Note re #15158); @us <= 0@ is the
-- caller's immediate-fire case ('registerTimeout' runs @cb@ directly).
expirationTime :: Prio -> Int -> Prio
expirationTime _now us | us <= 0 = 0
expirationTime now us
    | (maxBound - now) `quot` 1000 < fromIntegral us = maxBound
    | otherwise = now + 1000 * fromIntegral us

------------------------------------------------------------------------
-- Pre-fix lazy queue (regression witness)

-- | Lazy entry: fields deliberately bang-free, so
-- @adjust (+ delta)@ chains one suspended @(+)@ thunk per update.
data LEntry v = LEntry Prio v

-- | Lazy queue over 'Data.Map.Lazy': 'adjust' stores the application
-- thunk without forcing it, mirroring the pre-fix @(q' = g q)@ bind.
newtype LQueue v = LQ (LM.Map Unique (LEntry v))

lEmpty :: LQueue v
lEmpty = LQ LM.empty

lInsertNew :: Unique -> Prio -> v -> LQueue v -> LQueue v
lInsertNew k p v (LQ m) = LQ (LM.insert k (LEntry p v) m)

lAdjust :: (Prio -> Prio) -> Unique -> LQueue v -> LQueue v
lAdjust f k (LQ m) = LQ (LM.adjust (\(LEntry p v) -> LEntry (f p) v) k m)

lDelete :: Unique -> LQueue v -> LQueue v
lDelete k (LQ m) = LQ (LM.delete k m)

lSize :: LQueue v -> Int
lSize (LQ m) = LM.size m

lMinPrio :: LQueue v -> Maybe Prio
lMinPrio (LQ m) =
    LM.foldr (\(LEntry p _) acc -> Just (maybe p (min p) acc)) Nothing m

-- | Split expired entries, mirroring 'Q.atMost': entries with
-- @prio <= now@ fire (key order) and leave the queue. This is the single
-- forcing point, mirroring 'mkTimeout'.
lAtMost :: Prio -> LQueue v -> ([v], LQueue v)
lAtMost now (LQ m) =
    let (due, rest) = LM.partition (\(LEntry p _) -> p <= now) m
    in (map (\(LEntry _ v) -> v) (LM.elems due), LQ rest)

------------------------------------------------------------------------
-- Fixed strict queue

-- | Strict entry: forcing the constructor forces the priority, so each
-- update evaluates the old chain instead of suspending a new layer.
-- The value stays lazy (callbacks are never forced by the queue,
-- mirroring the pinned queue holding unevaluated 'TimeoutCallback's).
data SEntry v = SEntry !Prio v

-- | Strict queue: strict spine AND strict entries.
newtype SQueue v = SQ (SM.Map Unique (SEntry v))

sEmpty :: SQueue v
sEmpty = SQ SM.empty

sInsertNew :: Unique -> Prio -> v -> SQueue v -> SQueue v
sInsertNew k p v (SQ m) = SQ (SM.insert k (SEntry p v) m)

sAdjust :: (Prio -> Prio) -> Unique -> SQueue v -> SQueue v
sAdjust f k (SQ m) = SQ (SM.adjust (\(SEntry p v) -> SEntry (f p) v) k m)

sDelete :: Unique -> SQueue v -> SQueue v
sDelete k (SQ m) = SQ (SM.delete k m)

sSize :: SQueue v -> Int
sSize (SQ m) = SM.size m

sMinPrio :: SQueue v -> Maybe Prio
sMinPrio (SQ m) =
    SM.foldr (\(SEntry p _) acc -> Just (maybe p (min p) acc)) Nothing m

-- | Split expired entries, mirroring 'Q.atMost'.
sAtMost :: Prio -> SQueue v -> ([v], SQueue v)
sAtMost now (SQ m) =
    let (due, rest) = SM.partition (\(SEntry p _) -> p <= now) m
    in (map (\(SEntry _ v) -> v) (SM.elems due), SQ rest)
