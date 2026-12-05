-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Separate wide Word bit-reversal source family, frozen v1.12 LONG ops.
-- Only the original bitReverse32#/64# are admitted. Narrower widths stay
-- outside: bitReverse8#/16# live in the narrow lane. The pinned source
-- shape is the exact primop bitReverse32#/64# applied directly to its
-- formal: Word# -> Word# for the 32-bit lane, Word64# -> Word64# for
-- the 64-bit lane. Closure result and body result reps are width-specific
-- too; the width dispatches on the primop name only.
-- The owned JVM result chooses zero upper bits for the 32-bit lane;
-- native fixture observers compare only declared low32 bits BEFORE
-- stdout, not full native words. The 64-bit lane defines the full word.
-- Caller owes the SAME bounded fully validated original typed document,
-- jvm64 profile, original hash bindings and compiler-recorded method/banks.
-- Hashes assert provenance, not source correctness or fresh capture.
-- Actual original capture and native/JAR qualification remain BET/UNRUN.
-- LOWERING NOTE: each lane lowers to the canonical fixed @lreverse@
-- call admitted ONLY under gate native-plan-v1.12: the 32-bit lane
-- emits 18 ops (6 prologue + lload/lreverse/ldc_int 32/lushr/lstore +
-- 7 terminal) and the 64-bit lane 16 ops (6 + lload/lreverse/lstore +
-- 7 terminal). Both fit the frozen limitMaxInstructions = 64, so the
-- validating projector admits them. The retired 71-op SWAR lowering is
-- pinned as a cap-refusal regression in the Check module, never here.
module WordBitReverseWide (projectWordBitReverseWidePlan, assemble) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV12)
import PlanModel

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 linearizes the Ast-typed Word#/Word64# kernel projectors with
-- single-pass builders: emission fragments combine with 'assemble' (each
-- element consed once, left-to-right) instead of per-node @(++)@,
-- multi-stage lowering folds in one pass, and closed control tags match
-- with direct equality instead of @`elem`@ filters.
-- Outputs and refusal verdicts are byte-identical.
-- | Single-pass fragment assembly: each element is consed once,
-- left-to-right, with no repeated @(++)@ left-spine copy
-- (See Note [B3 Plan Word Arith Perf]).
assemble :: [[Op]] -> [Op]
assemble frags = foldr (\frag rest -> foldr (:) rest frag) [] frags

boundedName :: String -> Bool
boundedName [] = False
boundedName value = length (take 1048577 value) <= 1048576

ordinal :: Maybe Integer -> Bool
ordinal Nothing = True
ordinal (Just n) = n >= 0 && n <= 2147483647

valueIdentity :: Bool -> AstIdent -> Either String ()
valueIdentity top ident = do
  unless (identEntity ident == BindingEntity && identNamespace ident == "v"
      && identParent ident == Nothing && boundedName (identName ident)
      && ordinal (identOrdinal ident)) (Left "invalid complete value identity")
  if top
    then case (identUnit ident, identModule ident) of
      (Just unit, Just modul) | boundedName unit && boundedName modul -> Right ()
      _ -> Left "top identity must be fully qualified"
    else unless (identUnit ident == Nothing && identModule ident == Nothing
        && identOrdinal ident /= Nothing) (Left "formal must be an ordinal-bearing local")

-- Scan the complete bounded top list, including strings, before selecting.
-- Do not accept a prefix, erase an ordinal, or hide an ambiguous short key.
selectWorker :: WantedWorker -> AstDoc -> Either String (AstBinder, AstRhs)
selectWorker wanted doc = do
  (_, found) <- items 65537 Nothing (astItems doc)
  maybe (Left "wanted worker is absent") Right found
  where
    matches binder = let ident = binderIdent binder in
      identUnit ident == Just (wwUnit wanted) && identModule ident == Just (wwModule wanted)
      && identName ident == wwName wanted && identNamespace ident == wwNs wanted
    add found binder rhs
      | not (matches binder) = Right found
      | otherwise = case (found, rhs) of
          (Nothing, Just body) -> Right (Just (binder, body))
          (Nothing, Nothing) -> Left "wanted worker is a string"
          _ -> Left "wanted qualified worker is ambiguous"
    items :: Int -> Maybe (AstBinder, AstRhs) -> [AstItem]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    items fuel found [] = Right (fuel, found)
    items fuel found (item : rest)
      | fuel <= 0 = Left "typed selection bound exceeded"
      | otherwise = do
          (remaining, selected) <- case item of
            AstString binder _ -> do
              chosen <- add found binder Nothing
              Right (fuel - 1, chosen)
            AstBindGroup recursive binds -> do
              case (recursive, binds) of
                (_, []) -> Left "empty top binding group"
                (False, [_]) -> Right ()
                (False, _) -> Left "nonrecursive group must be a singleton"
                (True, _) -> Right ()
              bindings (fuel - 1) found binds
          items remaining selected rest
    bindings :: Int -> Maybe (AstBinder, AstRhs) -> [AstBind]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    bindings fuel found [] = Right (fuel, found)
    bindings fuel found (AstBind binder rhs : rest)
      | fuel <= 0 = Left "typed selection bound exceeded"
      | otherwise = do
          chosen <- add found binder (Just rhs)
          bindings (fuel - 1) chosen rest

canonicalMethod :: String -> Bool
canonicalMethod ('b' : digits) = not (null digits)
  && length (take 11 digits) <= 10 && all (\c -> c >= '0' && c <= '9') digits
  && (digits == "0" || take 1 digits /= "0")
  && (length digits < 10 || digits <= "2147483647")
canonicalMethod _ = False

data Width = Bits32 | Bits64

-- The original wide primops only. Narrower reversals refuse.
-- The 64-bit primop takes a Word64# formal, mirroring the clz64# lane.
originalWidth :: String -> Either String Width
originalWidth "bitReverse32#" = Right Bits32
originalWidth "bitReverse64#" = Right Bits64
originalWidth _ = Left "only the original wide bitReverse32#/64# are admitted"

-- Canonical fixed-call lowering over the frozen v1.12 LONG reversal op.
-- The 32-bit lane reverses the full word then shifts right by 32, so the
-- result is the reversal of the low 32 input bits with zero upper bits;
-- high input bits fall out of the shift. The 64-bit lane reverses the
-- full word directly.
reverseCode :: Width -> [Op]
reverseCode Bits32 = [OLLoad 2, OLReverse, OLdcInt 32, OLUShr, OLStore 4]
reverseCode Bits64 = [OLLoad 2, OLReverse, OLStore 4]

projectWordBitReverseWidePlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWordBitReverseWidePlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admissionV12 <- emitAdmissionV12 worker docHash sourceHash
  let admission = admissionV12 {aGate = planGateV112}
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  (formal, formalReps, closureReps, body) <- case rhs of
    AstClosure "reentrant" ccs [] [argument] expression (Just result) Nothing
      | ccs == "current" || ccs == "dont-care" -> do
          valueIdentity False (binderIdent argument)
          unless (binderExported argument == Nothing)
            (Left "formal representation/export differs")
          Right (binderIdent argument, binderReps argument, result, expression)
    _ -> Left "expected a closed nonprofiling reentrant unary Word closure without dead_end"
  width <- case body of
    AstOp (PrimOp name) [AstVar ident] bodyReps Nothing -> do
      selected <- originalWidth name
      valueIdentity False ident
      unless (ident == formal) (Left "bit-reverse complete formal differs")
      case selected of
        Bits32 -> do
          unless (formalReps == [AstRep "word"])
            (Left "formal representation/export differs")
          unless (closureReps == [AstRep "word"] && bodyReps == [AstRep "word"])
            (Left "result representation differs")
        Bits64 -> do
          unless (formalReps == [AstRep "word64"])
            (Left "formal representation/export differs")
          unless (closureReps == [AstRep "word64"] && bodyReps == [AstRep "word64"])
            (Left "result representation differs")
      Right selected
    _ -> Left "body must be one original direct wide bit reversal of its formal"
  let code = assemble
        [ [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2]
        , reverseCode width
        , [OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
