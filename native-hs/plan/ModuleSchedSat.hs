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
-- environment, so it MUST NOT be used for capturing (non-empty) sats;
-- only the fully-empty sat shares it. Any non-empty sat uses the
-- cloning 'Pap' constructor, never @unsafeSharingEnv@ (which exists
-- only for recursive groups that fill slots after construction and
-- then @seal@).
module ModuleSchedSat
  ( SatCapture (..)
  , SatCaptureSite (..)
  , repRefTag
  , repWordTag
  , satCapturePlan
  , satPrivateInfo
  , satCaptureOps
  , captureSlotEnv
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

-- | Pap env tag bytes, matching @ghcjvm.rts.Abi@: reference lanes ride
-- tag 0 (@REP_REF@), word lanes ride tag 1 (@REP_INT@). The tags vector
-- carries one byte per captured argument in canonical order (words
-- first, then refs), so its length is always words-plus-refs, as the
-- cloning @Pap@ constructor requires.
repRefTag, repWordTag :: Int
repRefTag = 0
repWordTag = 1

-- | Slot environment (parent-assigned physical local per free ident)
-- to Pap construction op sequence, using only the EXISTING
-- 'FinishedOp' vocabulary. Capturing sats ride bounded
-- @FNewWordArray@/@FNewRefArray@/@FNewByteArray@ allocations
-- (explicit source-bound counts, 0..64), the existing element stores
-- (@FArrayStoreLong@ for words, @FArrayStore@ for refs,
-- @FArrayStoreByte@ for tags) and the cloning @Pap@ @new@/@<init>@
-- triple. A fully-empty sat (no word and no ref frees) instead shares
-- the runtime's canonical empty environment through the admitted
-- @Pap.ofFunction@ triple over the action row: no env array, no Pap
-- allocation and no clone after the first call, exactly the shared
-- empty-env shape the carrier already blesses. Emission stays
-- straight-line with no loops, no new RTS interface and no
-- hand-written runtime.
--
-- Env store/load order mirrors @fillLocalFunValuesEnv@: 'FLoadWord'
-- per word free then 'FLoadRef' per ref free, each in
-- 'schedSatFree' order; the tags vector follows the same canonical
-- order (word tags first, then ref tags).
--
-- Parent call contract for the stable capture helper (load prefixes
-- plus site slots plus the capture env tags/order in, op plan or
-- precise diagnostic out):
--
-- * Argument order and meaning: the 'SatCapture' (planned env lanes in
--   canonical order, hence the tags/order) first, the slot environment
--   (one physical local per free ident) second, the 'SatCaptureSite'
--   (descriptor/action load prefixes plus scratch, action and bound
--   slots) third.
-- * Who allocates: the parent owns the private FUNCTION row (source
--   formal arity, incoming env lanes) and the PAP descriptor row, the
--   free-variable locals, the @max_locals@ bound and every scratch
--   slot; the helper allocates nothing and only checks.
-- * Before/after: the parent splices the returned plan at the sat
--   construction point; on @Left@ it reports the diagnostic and emits
--   nothing. Each prefix must leave exactly one @Info@ on the stack;
--   every slot must satisfy 2 <= slot < @max_locals@ (slots 0 and 1
--   are the receiver and the fiber); the four scratch/action slots must
--   be pairwise distinct and disjoint from the env slots; each lane
--   count must fit the 0..64 source bound.
-- * MethodInfo rows: the helper allocates none; the parent files the
--   action FUNCTION row and the PAP descriptor row it already owns.
--
-- | The construction site the parent supplies: info-load prefixes for
-- the Pap descriptor and the action FUNCTION (scaffold-owned private
-- infos, mirroring the module @infos@ table loads), three scratch
-- locals holding the built env arrays (parent-assigned beyond its
-- method bank, since the constructor takes the arrays after @new@),
-- the local receiving the Pap value, and the enclosing method
-- @max_locals@ bounding every slot checked above.
data SatCaptureSite = SatCaptureSite
  { satDescCode :: [FinishedOp]
  , satFunCode :: [FinishedOp]
  , satWordsSlot :: Int
  , satRefsSlot :: Int
  , satTagsSlot :: Int
  , satActionSlot :: Int
  , satMaxLocals :: Int
  } deriving (Eq, Show)

-- | Width-correct capture environment layout shared by every sat
-- lane: every word is a JVM long occupying two locals
-- (@FStoreWord@/@FLoadWord@), so word slots stride by two from 2
-- and reference slots follow after the last word half. Zipping
-- words and refs into one @[2..]@ stream would overlap the second
-- word with the first ref. Returns the slot env plus the count of
-- consumed slots (the exclusive bound: env occupies @[2..2+n)@).
captureSlotEnv :: [AstIdent] -> [AstIdent] -> ([(AstIdent, Int)], Int)
captureSlotEnv wordIds refIds =
  let wordSlots = zip wordIds [2, 4 ..]
      refBase = 2 + 2 * length wordIds
  in (wordSlots ++ zip refIds [refBase ..], 2 * length wordIds + length refIds)

satCaptureOps :: SatCapture -> [(AstIdent, Int)] -> SatCaptureSite -> Either String [FinishedOp]
satCaptureOps capture slotEnv site = do
  let maxLocals = satMaxLocals site
  checkPrefix "Pap descriptor" (satDescCode site)
  checkPrefix "action FUNCTION" (satFunCode site)
  checkSlot maxLocals "words array" (satWordsSlot site)
  checkSlot maxLocals "refs array" (satRefsSlot site)
  checkSlot maxLocals "tags array" (satTagsSlot site)
  checkSlot maxLocals "action value" (satActionSlot site)
  wordSlots <- mapM (resolveSlot maxLocals slotEnv) (satFreeW capture)
  refSlots <- mapM (resolveSlot maxLocals slotEnv) (satFreeR capture)
  checkScratch (wordSlots ++ refSlots)
    [satWordsSlot site, satRefsSlot site, satTagsSlot site, satActionSlot site]
  let nw = length wordSlots
      nr = length refSlots
  unless (nw <= 64 && nr <= 64 && nw + nr <= 64)
    (Left "scheduling sat capture env arrays exceed the 0..64 source bound")
  let fillWord i slot = [FDup, FLdcInt i, FLoadWord slot, FArrayStoreLong]
      fillRef i slot = [FDup, FLdcInt i, FLoadRef slot, FArrayStore]
      fillTag i tag = [FDup, FLdcInt i, FLdcInt tag, FArrayStoreByte]
      tags = replicate nw repWordTag ++ replicate nr repRefTag
  -- Note [Pap.ofN for sat capture]: @Pap@ is abstract sealed, so the
  -- non-empty capture goes through the cloning static factory @Pap.ofN@
  -- (the exact successor of the retired public constructor), never
  -- @new Pap@ \/ @Pap.<init>@ (which throws InstantiationError at run
  -- time). The factory takes (descriptor, function, words, refs, tags,
  -- arityLeft) in that order and returns the Pap, so no NEW\/DUP.
  --
  -- A fully-empty sat closes over nothing: share the canonical empty
  -- environment through @Pap.ofFunction@ over the action row instead
  -- of allocating three empty arrays plus a Pap plus three clones.
  -- The descriptor prefix stays a required (parent-owned) site input
  -- but is unconsumed here; the action prefix feeds @ofFunction@
  -- exactly like every other admitted call site.
  if nw == 0 && nr == 0
    then pure (satFunCode site
      ++ [ FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
         , FStoreRef (satActionSlot site)
         ])
    else pure $
    [FNewWordArray nw] ++ concat (zipWith fillWord [0..] wordSlots) ++ [FStoreRef (satWordsSlot site)]
    ++ [FNewRefArray nr] ++ concat (zipWith fillRef [0..] refSlots) ++ [FStoreRef (satRefsSlot site)]
    ++ [FNewByteArray (nw + nr)] ++ concat (zipWith fillTag [0..] tags) ++ [FStoreRef (satTagsSlot site)]
    ++ satDescCode site
    ++ satFunCode site
    ++ [ FLoadRef (satWordsSlot site), FLoadRef (satRefsSlot site)
       , FLoadRef (satTagsSlot site), FLdcInt (satArityLeft capture)
       , FInvokeStatic "ghcjvm.rts.Pap" "ofN"
           "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;"
       , FStoreRef (satActionSlot site)
       ]

-- | A load prefix must leave exactly one @Info@ on the stack, so an
-- empty prefix refuses rather than letting the @Pap.ofN@ call pop
-- garbage.
checkPrefix :: String -> [FinishedOp] -> Either String ()
checkPrefix what prefix =
  unless (not (null prefix))
    (Left ("scheduling sat capture " ++ what ++ " load prefix is empty"))

-- | Method locals 0 and 1 are the receiver and the fiber; Haskell
-- locals live at 2 <= slot < @max_locals@.
checkSlot :: Int -> String -> Int -> Either String ()
checkSlot maxLocals what slot =
  unless (2 <= slot && slot < maxLocals)
    (Left ("scheduling sat capture " ++ what ++ " slot " ++ show slot ++ " is outside method locals"))

-- | Scratch and action slots stay pairwise distinct (each holds a
-- different built array or the Pap value) and disjoint from the env
-- slots (whose loads run before the scratch stores land).
checkScratch :: [Int] -> [Int] -> Either String ()
checkScratch envSlots scratch = do
  unless (allDistinct scratch)
    (Left "scheduling sat capture scratch slots must be pairwise distinct")
  case filter (`elem` scratch) envSlots of
    [] -> pure ()
    (slot : _) ->
      Left ("scheduling sat capture scratch slot " ++ show slot ++ " collides with an environment slot")
  where
    allDistinct :: [Int] -> Bool
    allDistinct [] = True
    allDistinct (slot : rest) = slot `notElem` rest && allDistinct rest

-- | Resolve one canonical-lane free ident to its parent-assigned
-- physical local by FULL 'AstIdent' equality, inside method locals.
resolveSlot :: Int -> [(AstIdent, Int)] -> AstIdent -> Either String Int
resolveSlot maxLocals slotEnv ident =
  case [slot | (free, slot) <- slotEnv, free == ident] of
    [slot]
      | 2 <= slot && slot < maxLocals -> Right slot
      | otherwise -> Left ("scheduling sat capture slot for free variable " ++ identName ident ++ " is outside method locals")
    [] -> Left ("scheduling sat capture slot for free variable " ++ identName ident ++ " is missing")
    _ -> Left ("scheduling sat capture slot for free variable " ++ identName ident ++ " is ambiguous")
