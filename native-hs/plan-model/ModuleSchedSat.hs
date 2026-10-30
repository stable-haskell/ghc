-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Sat-action capture planning for the MVar-sequencing spine family.
--
-- A sat let binds one non-recursive re-entrant action closure over a
-- single VOID formal ('ModuleSchedSeq.SchedSat'): the action value must
-- close over its free environment in a 'Pap' whose physical incoming
-- lanes are exactly that environment. The source formal arity stays one
-- (the erased VOID formal); free variables are never lifted into it.
--
-- This mirrors @Codegen.allocateLocalFunValues@\/
-- @fillLocalFunValueEnvs@: private FUNCTION entries whose incoming lanes
-- carry the free environment ahead of the source formals, with
-- @arityLeft@ equal to the source formal count and zero-width\/VOID
-- formals excluded from lanes. 'Pap.ofFunction' builds an EMPTY
-- environment and MUST NOT be used for capturing sats; the
-- non-recursive case uses the cloning 'Pap' constructor, never
-- @unsafeSharingEnv@ (which exists only for recursive groups that fill
-- slots after construction and then @seal@).
module ModuleSchedSat
  ( SatCapture (..)
  , SatCaptureSite (..)
  , satCapturePlan
  , satPrivateInfo
  , satCaptureOps
  ) where

import Control.Monad (unless)
import FinishedMethod (FinishedOp (..))
import Jstg.Ast (AstBinder, AstIdent, AstRep (..), binderIdent, binderReps, identName)
import ModuleSchedSeq (SchedSat (..))

-- | A planned sat capture: the action closure, its free environment
-- split into word and reference lanes (words first, in canonical
-- order), and the Pap @arityLeft@ (always the single VOID source
-- formal).
data SatCapture = SatCapture
  { satAction :: AstIdent
  , satFreeW :: [AstIdent]
  , satFreeR :: [AstIdent]
  , satArityLeft :: Int
  } deriving (Eq, Show)

-- | Physical lane of one free variable: a word-lane free rides the Pap
-- @words@ vector, a reference-lane free rides the Pap @refs@ vector.
data FreeLane = FreeWord | FreeRef
  deriving (Eq, Show)

-- | Resolve the sat free list against the in-scope binders (spine
-- formals plus site binders, supplied by the parent). Every free ident
-- is looked up by FULL 'AstIdent' equality: an absent or ambiguous
-- ident refuses, never guesses. VOID-rep frees refuse as
-- unrepresentable (VOID is zero-width and erased). Lane order is
-- canonical: words first, then refs, each in 'schedSatFree' order.
satCapturePlan :: [AstBinder] -> SchedSat -> Either String SatCapture
satCapturePlan scope sat = do
  case binderReps (schedSatFormal sat) of
    [] -> pure ()
    _ -> Left "scheduling sat formal is not the single VOID source formal"
  (freeW, freeR) <- resolveFrees scope (schedSatFree sat)
  pure (SatCapture (schedSatBinder sat) freeW freeR 1)

-- | Split resolved frees into word and reference lanes.
resolveFrees :: [AstBinder] -> [AstIdent] -> Either String ([AstIdent], [AstIdent])
resolveFrees scope frees = go frees [] []
  where
    go :: [AstIdent] -> [AstIdent] -> [AstIdent] -> Either String ([AstIdent], [AstIdent])
    go [] accW accR = Right (reverse accW, reverse accR)
    go (ident : rest) accW accR = do
      lane <- resolveLane scope ident
      case lane of
        FreeWord -> go rest (ident : accW) accR
        FreeRef -> go rest accW (ident : accR)

-- | Resolve one free ident to its lane by FULL 'AstIdent' lookup in
-- the binder list.
resolveLane :: [AstBinder] -> AstIdent -> Either String FreeLane
resolveLane scope ident =
  case [binderReps binder | binder <- scope, binderIdent binder == ident] of
    [] -> Left ("scheduling sat free variable " ++ identName ident ++ " is not in scope")
    [reps] -> classifyLane ident reps
    _ -> Left ("scheduling sat free variable " ++ identName ident ++ " is ambiguous in scope")

-- | Lane by representation spelling, resolved against the actual
-- pinned-frontend captures: @lifted@ rides @refs@, @int@ rides
-- @words@, and @unlifted@ 'MVar#' rides @refs@ (a single-reference
-- carrier is a physical reference lane, mirroring the @Con$R1@ read
-- window). Anything else, including VOID, refuses rather than
-- guesses; VOID is zero-width and erased, never a Pap lane.
classifyLane :: AstIdent -> [AstRep] -> Either String FreeLane
classifyLane ident reps = case reps of
  [] -> Left ("scheduling sat free variable " ++ identName ident ++ " is VOID and unrepresentable")
  [AstRep "lifted"] -> Right FreeRef
  [AstRep "unlifted"] -> Right FreeRef
  [AstRep "int"] -> Right FreeWord
  _ -> Left ("scheduling sat free variable " ++ identName ident ++ " has an unsupported representation")

-- | The scaffold-owned private FUNCTION Info row for a planned sat
-- capture: @(name, formalArity, incomingW, incomingR)@. The formal
-- arity stays the source count (one: the single VOID formal, free
-- variables excluded); the physical incoming lanes are the free
-- environment (the Pap descriptor for the value itself is @name\/"pap"@,
-- per @Pap.descriptor@).
satPrivateInfo :: SatCapture -> (String, Int, Int, Int)
satPrivateInfo capture =
  (identName (satAction capture), 1, length (satFreeW capture), length (satFreeR capture))

-- | Slot environment (parent-assigned physical local per free ident)
-- to Pap construction op sequence.
--
-- Survey: no listed 'FinishedOp' allocates @Object[]@\/@long[]@\/@byte[]@
-- arrays (@FNew@ names a class for @new@ only; 'FArrayStore',
-- 'FArrayStoreLong', 'FArrayLoad' and 'FArrayLoadLong' operate on
-- existing arrays; there is no @newarray@\/@anewarray@\/@multianewarray@
-- or @bastore@), and no helper in @ModuleRuntimeMVar@ allocates env
-- arrays either (it news the @MVar@ class and stages banks\/transfers).
-- The env-store\/load prefix below ('FLoadWord' per word free,
-- 'FLoadRef' per ref free, in canonical lane order, mirroring the
-- @fillLocalFunValueEnvs@ word\/ref fills) is exactly expressible with
-- listed ops and is retained so the staged split stays visible; the
-- construction step itself refuses with the array-alloc proposal.
--
-- Proposed additive 'FinishedOp' vocabulary (bounded, straight-line,
-- no loops):
--
-- * @FNewWordArray Int@ -- @new long[count]@ for the Pap @words@ lane
-- * @FNewRefArray Int@ -- @new Object[count]@ for the Pap @refs@ lane
-- * @FNewByteArray Int@ -- @new byte[count]@ for the Pap @argReps@ lane
--
-- Each count is an explicit @Int@ immediate equal to its lane length
-- (word count, ref count, word-plus-ref total), hence bounded by the
-- sat free-list length (at most 62 slots); empty lanes pass count 0.
-- Emission stays straight-line (one allocation per lane, then the
-- existing element stores and the cloning @Pap@ @new@\/@\<init\>@
-- triple), with no loops, no new RTS interface and no hand-written
-- runtime. The mechanical writer, envelope schema and validator windows
-- admit these spellings only with their exact descriptors (R3 array
-- decision: 0..64 source-bound counts, @Object[]@ only).
--
-- The parent supplies the construction site: info-load prefixes for
-- the Pap descriptor and the action FUNCTION (scaffold-owned private
-- infos, mirroring the module @infos@ table loads), three scratch
-- locals holding the built env arrays (parent-assigned beyond its
-- method bank, since the constructor takes the arrays after @new@),
-- and the local receiving the Pap value.
data SatCaptureSite = SatCaptureSite
  { satDescCode :: [FinishedOp]
  , satFunCode :: [FinishedOp]
  , satWordsSlot :: Int
  , satRefsSlot :: Int
  , satTagsSlot :: Int
  , satActionSlot :: Int
  } deriving (Eq, Show)

satCaptureOps :: SatCapture -> [(AstIdent, Int)] -> SatCaptureSite -> Either String [FinishedOp]
satCaptureOps capture slotEnv site = do
  wordSlots <- mapM (resolveSlot slotEnv) (satFreeW capture)
  refSlots <- mapM (resolveSlot slotEnv) (satFreeR capture)
  unless (null wordSlots)
    (Left "scheduling sat capture needs word env byte tags (proposed)")
  let nw = length wordSlots
      nr = length refSlots
      fillWord i slot = [FDup, FLdcInt i, FLoadWord slot, FArrayStoreLong]
      fillRef i slot = [FDup, FLdcInt i, FLoadRef slot, FArrayStore]
  pure $
    [FNewWordArray nw] ++ concat (zipWith fillWord [0..] wordSlots) ++ [FStoreRef (satWordsSlot site)]
    ++ [FNewRefArray nr] ++ concat (zipWith fillRef [0..] refSlots) ++ [FStoreRef (satRefsSlot site)]
    ++ [FNewByteArray (nw + nr), FStoreRef (satTagsSlot site)]
    ++ [FNew "ghcjvm.rts.Pap", FDup]
    ++ satDescCode site
    ++ satFunCode site
    ++ [ FLoadRef (satWordsSlot site), FLoadRef (satRefsSlot site)
       , FLoadRef (satTagsSlot site), FLdcInt (satArityLeft capture)
       , FInvokeSpecial "ghcjvm.rts.Pap" "<init>"
           "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)V"
       , FStoreRef (satActionSlot site)
       ]

-- | Resolve one canonical-lane free ident to its parent-assigned
-- physical local by FULL 'AstIdent' equality.
resolveSlot :: [(AstIdent, Int)] -> AstIdent -> Either String Int
resolveSlot slotEnv ident =
  case [slot | (free, slot) <- slotEnv, free == ident] of
    [slot] -> Right slot
    [] -> Left ("scheduling sat capture slot for free variable " ++ identName ident ++ " is missing")
    _ -> Left ("scheduling sat capture slot for free variable " ++ identName ident ++ " is ambiguous")
