-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Physical emission for an already-admitted direct FP comparison.
--
-- The caller first runs FpCompare.projectFpCompareSpec on the original,
-- fully validated document with these same worker/method/hash arguments.
-- FpCompareSpec does not carry provenance: this function cannot establish
-- that prerequisite or replace the source gate. Hashes remain assertions.
-- No source operation, formal identity or operand order is reconstructed.
--
-- Float# bits occupy the low 32 bits of a Fiber word; Double# uses all
-- 64 bits. JVM FP values are transient operand-stack values only. The
-- comparison int is spilled before every branch and all labels have an
-- empty operand stack. Both arms write a LONG 0/1 to w[0], then RETURN2.
module FpCompareEmit (emitFpComparePlan, splitFinalArm) where

import Control.Monad (unless)
import FpCompare
  ( Arm (..), CmpTest (..), FpCmpOp (..), FpCompareSpec (..)
  , FpLane (..), cascadeFor, cmpOpFor )
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel

-- | Consume the admitted spec last, following sibling projector hash order.
-- The fixed bank contract is w[0]/w[1], including when the admitted source
-- references them in reversed order or uses one formal twice.
emitFpComparePlan
  :: WantedWorker -> MethodSpec -> String -> String -> FpCompareSpec
  -> Either String Plan
emitFpComparePlan want method docHash sourceHash spec = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  original <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "FP comparison wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "FP comparison argument banks must be exactly (0,1)")
  unless (canonicalMethod (msName method))
    (Left "FP comparison method name is not a canonical bounded b<label>")
  let admittedSlot slot = slot == 2 || slot == 4
  unless (admittedSlot (specLeftSlot spec) && admittedSlot (specRightSlot spec))
    (Left "FP comparison operand slot is not an admitted formal slot")
  unless (specCmp spec == cmpOpFor (specLane spec) (specRel spec))
    (Left "FP comparison operation disagrees with admitted lane/relation")
  -- The cascade's final arm is the default: split it off without the old
  -- double 'reverse' (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
  (tests, fallback) <- case splitFinalArm (cascadeFor (specRel spec)) of
    Nothing -> Left "FP comparison cascade has no final default"
    Just (nonDefault, Arm Nothing value) -> do
      branches <- concat <$> mapM testArm nonDefault
      destination <- valueLabel value
      Right (branches, destination)
    Just (_, _) -> Left "FP comparison cascade has no final default"
  let admission = original {aGate = planGateV16}
      readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      load slot = case specLane spec of
        FpFloat -> [OLLoad slot, OL2I, OIntBitsToFloat]
        FpDouble -> [OLLoad slot, OLongBitsToDouble]
      -- Single-pass code assembly: one `concat` traversal instead
      -- of a left-nested `(++)` spine
      -- (See Note [B3 Plan Fp Mod Perf]).
      code = concat
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , load (specLeftSlot spec)
        , load (specRightSlot spec)
        , [physicalCmp (specCmp spec), OIStore 6]
        , tests
        , [OGoto fallback]
        , [ OLabel "fp_false" [0, 1, 2, 4, 6], OLdcLong 0, OLStore 8
          , OGoto "fp_join"
          , OLabel "fp_true" [0, 1, 2, 4, 6], OLdcLong 1, OLStore 8
          , OLabel "fp_join" [0, 1, 2, 4, 6, 8]
          , OALoad 1, OGetField, OLdcInt 0, OLLoad 8, OLAStore
          , OLdcInt 2, OIReturn ]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved
        [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 1 TyInt, SlotDecl 8 2 TyLong]
        code admission
  validatePlan plan
  Right plan

canonicalMethod :: String -> Bool
canonicalMethod ('b' : digits) = canonical digits
  where
    canonical "0" = True
    canonical text@(first : _) = first >= '1' && first <= '9'
      && length text <= 10 && all (\c -> c >= '0' && c <= '9') text
      && (length text < 10 || text <= "2147483647")
    canonical [] = False
canonicalMethod _ = False

physicalCmp :: FpCmpOp -> Op
physicalCmp FCmpG = OFCmpG
physicalCmp FCmpL = OFCmpL
physicalCmp DCmpG = ODCmpG
physicalCmp DCmpL = ODCmpL

valueLabel :: Integer -> Either String String
valueLabel 0 = Right "fp_false"
valueLabel 1 = Right "fp_true"
valueLabel _ = Left "FP comparison cascade result is not 0/1"

testArm :: Arm -> Either String [Op]
testArm (Arm (Just test) value) = do
  target <- valueLabel value
  Right [OILoad 6, case test of IsZero -> OIfeq target; IsNegative -> OIflt target]
testArm (Arm Nothing _) = Left "FP comparison cascade has an early default"

-- | Split an admitted cascade into its non-default prefix and final
-- default arm. Total replacement for the old partial 'last'/'init'
-- pair: @[]@ refuses ('Nothing'); every non-empty list yields exactly
-- its prefix and final arm via explicit strict recursion, so the
-- single-element cascade yields @([], final)@ with no indexing.
splitFinalArm :: [Arm] -> Maybe ([Arm], Arm)
splitFinalArm [] = Nothing
splitFinalArm [final] = Just ([], final)
splitFinalArm (x : xs) = case splitFinalArm xs of
  Just (prefix, final) ->
    let prefix' = x : prefix in prefix' `seq` Just (prefix', final)
  Nothing -> Nothing
