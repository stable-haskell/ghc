-- SPDX-License-Identifier: Apache-2.0
-- | Pure closed-body adapter: classified 'Plan' bodies to
-- 'FinishedMethod' carriers, mechanical only.
--
-- The adapter consumes exactly one validated whole-method 'Plan' as
-- classified by the 'PlanRoute' lanes (scalar\/case\/local-join\/
-- quotient families) and replays its ops 1:1 into the additive
-- 'FinishedOp' vocabulary. Every operand, slot, local label and bank
-- index is preserved verbatim: the original family gates, slot tables
-- and definite-initialization lists ride 'validatePlan' unchanged, and
-- the prescribed banks @w0,w1->w0@ are never remapped (the unary lanes
-- enforce bank 0 at the route; this adapter keeps whatever the family
-- spelled).
--
-- Source identity is attached explicitly at this boundary: 'WantedWorker'
-- and 'WorkerIdent' omit entity\/ordinal\/parent, so the caller supplies
-- the full resolved 'LinkMetadata.Identity' plus the produced block
-- label and the info records. The adapter cross-checks the identity
-- against the plan worker (unit\/module\/name\/ns) and the label against
-- the plan method (@b<label>@), then runs 'validatePlan' before mapping
-- a single op. Anything outside the pure physical ops refuses with the
-- owning seam named:
--
-- * @get_own_info@\/@put_next@ refuse: the v1.5 resolved tail-transfer
--   seam, owned by a later writer;
-- * @reserve@\/@reserve_failed@\/@push_w@\/@push_info@\/@pop_info@\/
--   @pop_w@\/@get_callee_info@\/@resume_info@ refuse: the v1.11
--   reserve\/resume frame seam, owned by a later writer.
--
-- No new allocation or safepoint protocol is introduced: the adapter
-- emits no allocation-charge call and no frame op. @runMainIO@\/entry\/
-- CAF\/control semantics around the worker are untouched; they belong
-- to other lanes and never enter this mapping. Local @bN@ labels stay
-- local: no global module label is invented. Generic module collection
-- (@ModuleEnvelope@\/@ModuleScaffold@\/@ModuleCodeWriter@\/
-- @ModuleProduce@\/@PlanReplay@) is a later seam owned by the
-- integrator.
--
-- The mechanical Java precedent (@PlanReplay@, replay function) maps
-- each listed op into exactly one @CodeBuilder@ call and owns only
-- fixed scaffolding; this adapter mirrors that 1:1 discipline
-- Haskell-side so the writer needs one new replay arm per new bare op
-- plus the eight fixed-triple static replays under its existing
-- @invokestatic@ arm.
module FinishedBodyAdapter
  ( adaptPureBody
  , adaptPureOp
  , bodyMaxLocalsFold
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , MethodInfo
  )
import PlanModel
  ( MethodRef (..)
  , Op (..)
  , Plan (..)
  , SlotDecl (..)
  , WorkerIdent (..)
  , planDescriptor
  , validatePlan
  )

-- | Adapt one classified pure plan body to its finished carrier. The
-- full resolved source identity, the produced block label and the info
-- records arrive explicitly; pure bodies carry no info references, so
-- callers pass @[]@ until the module-wide allocation seam lands.
adaptPureBody :: LM.Identity -> Integer -> [MethodInfo] -> Plan -> Either String FinishedMethod
adaptPureBody ident label infos plan = do
  checkIdentAgreement ident (pWorker plan)
  checkLabelAgreement label (pMethod plan)
  validatePlan plan
  code <- mapM adaptPureOp (pCode plan)
  Right
    ( FinishedMethod
        { fmBinding = ident
        , fmOwner = mOwner (pMethod plan)
        , fmName = mName (pMethod plan)
        , fmDescriptor = planDescriptor
        , fmDocHash = pDocHash plan
        , fmSrcHash = pSrcHash plan
        , fmMaxLocals = bodyMaxLocals (pSlots plan)
        , fmInfos = infos
        , fmCode = code
        }
    )

-- | The supplied identity must resolve to the plan worker: @binding@
-- entity with agreeing unit\/module\/name\/ns. Ordinal and parent are
-- the parts 'WorkerIdent' omits, so they are carried, not refused,
-- apart from the wire int32 bound the manifest codec pins.
checkIdentAgreement :: LM.Identity -> WorkerIdent -> Either String ()
checkIdentAgreement ident worker = do
  unless (LM.identEntity ident == "binding")
    (Left "pure adapter identity entity is not binding")
  unless (LM.identUnit ident == wUnit worker)
    (Left "pure adapter identity unit differs from plan worker")
  unless (LM.identModule ident == wModule worker)
    (Left "pure adapter identity module differs from plan worker")
  unless (LM.identName ident == wName worker)
    (Left "pure adapter identity name differs from plan worker")
  unless (LM.identNs ident == wNs worker)
    (Left "pure adapter identity ns differs from plan worker")
  case LM.identOrd ident of
    Nothing -> Right ()
    Just n ->
      unless (0 <= n && n <= 2147483647)
        (Left "pure adapter identity ord out of int range")

-- | The supplied block label must own the plan method name.
checkLabelAgreement :: Integer -> MethodRef -> Either String ()
checkLabelAgreement label method =
  unless (mName method == "b" ++ show label)
    (Left "pure adapter label disagrees with plan method name")

-- | Physical local count from the validated slot table: receiver and
-- fiber plus every declared interval, mirroring 'checkSlots' usage.
-- 'validatePlan' already caps this at @max_slots@.
bodyMaxLocals :: [SlotDecl] -> Int
bodyMaxLocals = bodyMaxLocalsFold

-- Note [B3 Adapter Single-Pass Max]
-- The local count used to materialize the whole occupied index list
-- ('concatMap' expansion plus a 'maximum' pass). 'bodyMaxLocalsFold'
-- folds the running maximum in one strict pass with no intermediate
-- list (See Note [B3 Native Plan Core Perf] in PlanModel).

-- | Single-pass strict maximum over slot intervals: the same count
-- as the old expand-then-maximum with no intermediate list.
bodyMaxLocalsFold :: [SlotDecl] -> Int
bodyMaxLocalsFold = go 2
  where
    go acc [] = acc
    go acc (decl : decls) =
      -- A degenerate zero-width interval occupies nothing, exactly as
      -- the old expansion (which materialized no index for it).
      let acc' = if sCat decl <= 0 then acc else max acc (sStart decl + sCat decl)
      in acc' `seq` go acc' decls

-- | Map one pure physical op to its finished carrier op. Structural
-- loads, stores, constants, the Fiber word-bank triple, branches and
-- returns reuse the existing vocabulary; the remaining pure physical
-- ops use the additive slice-3 vocabulary. Tail-transfer and frame ops
-- refuse with their owning seam; the match is exhaustive by
-- construction so a future op breaks compilation here, loudly, instead
-- of slipping through.
adaptPureOp :: Op -> Either String FinishedOp
adaptPureOp op = case op of
  OALoad slot -> Right (FLoadRef slot)
  OLLoad slot -> Right (FLoadWord slot)
  OILoad slot -> Right (FLoadInt slot)
  OLStore slot -> Right (FStoreWord slot)
  OIStore slot -> Right (FStoreInt slot)
  OLdcLong n
    | -9223372036854775808 <= n && n <= 9223372036854775807 -> Right (FLdcLong n)
    | otherwise -> Left "pure adapter ldc_long out of int64 range"
  OLdcInt n
    | -2147483648 <= n && n <= 2147483647 -> Right (FLdcInt (fromInteger n))
    | otherwise -> Left "pure adapter ldc_int out of int32 range"
  OGetField -> Right (FGetField "ghcjvm.rts.Fiber" "w" "[J")
  OLALoad -> Right (FArrayLoadLong)
  OLAStore -> Right (FArrayStoreLong)
  OLAdd -> Right FLAdd
  OLSub -> Right FLSub
  OLMul -> Right FLMul
  OLCmp -> Right FLCmp
  OLAnd -> Right FLAnd
  OLOr -> Right FLOr
  OLXor -> Right FLXor
  OLShl -> Right FLShl
  OLShr -> Right FLShr
  OLUShr -> Right FLUShr
  OLReverse -> Right (FInvokeStatic "java.lang.Long" "reverse" "(J)J")
  OLUDiv -> Right (FInvokeStatic "java.lang.Long" "divideUnsigned" "(JJ)J")
  OLURem -> Right (FInvokeStatic "java.lang.Long" "remainderUnsigned" "(JJ)J")
  OL2I -> Right FL2I
  OIntBitsToFloat -> Right (FInvokeStatic "java.lang.Float" "intBitsToFloat" "(I)F")
  OFloatToRawIntBits -> Right (FInvokeStatic "java.lang.Float" "floatToRawIntBits" "(F)I")
  OLongBitsToDouble -> Right (FInvokeStatic "java.lang.Double" "longBitsToDouble" "(J)D")
  ODoubleToRawLongBits -> Right (FInvokeStatic "java.lang.Double" "doubleToRawLongBits" "(D)J")
  OFAdd -> Right FFAdd
  ODAdd -> Right FDAdd
  OFMul -> Right FFMul
  ODMul -> Right FDMul
  OFDiv -> Right FFDiv
  ODDiv -> Right FDDiv
  OFF2d -> Right FF2D
  OD2f -> Right FD2F
  ODSqrt -> Right (FInvokeStatic "java.lang.Math" "sqrt" "(D)D")
  OI2L -> Right FI2L
  OFCmpG -> Right FFCmpG
  OFCmpL -> Right FFCmpL
  ODCmpG -> Right FDCmpG
  ODCmpL -> Right FDCmpL
  OIfeq target -> Right (FIfEq target)
  OIflt target -> Right (FIfLt target)
  OGoto target -> Right (FGoto target)
  OLabel name _ -> Right (FLabel name)
  OIReturn -> Right FIReturn
  OGetOwnInfo _ -> Left "pure adapter refuses get_own_info: v1.5 tail-transfer seam"
  OPutNext -> Left "pure adapter refuses put_next: v1.5 tail-transfer seam"
  OReserve _ _ -> Left "pure adapter refuses reserve: v1.11 frame seam"
  OReserveFailed -> Left "pure adapter refuses reserve_failed: v1.11 frame seam"
  OPushW -> Left "pure adapter refuses push_w: v1.11 frame seam"
  OPushInfo -> Left "pure adapter refuses push_info: v1.11 frame seam"
  OPopInfo -> Left "pure adapter refuses pop_info: v1.11 frame seam"
  OPopW -> Left "pure adapter refuses pop_w: v1.11 frame seam"
  OGetCalleeInfo _ -> Left "pure adapter refuses get_callee_info: v1.11 frame seam"
  OResumeInfo _ -> Left "pure adapter refuses resume_info: v1.11 frame seam"
