-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Separate wide Word bit-reversal source family, existing v1.2 LONG ops.
-- Only the original bitReverse32# is admitted. Narrower widths stay
-- outside: bitReverse8#/16# live in the narrow lane, and bitReverse64#
-- stays outside this slice. The pinned source shape is the exact primop
-- bitReverse32# applied directly to its formal, Word# -> Word#.
-- The owned JVM result chooses zero upper bits; native fixture observers
-- compare only declared low32 bits BEFORE stdout, not full native words.
-- Caller owes the SAME bounded fully validated original typed document,
-- jvm64 profile, original hash bindings and compiler-recorded method/banks.
-- Hashes assert provenance, not source correctness or fresh capture.
-- Actual original capture and native/JAR qualification remain BET/UNRUN.
-- CAP NOTE: the exact five-stage LONG lowering below emits 71 ops
-- (6 prologue + 4*12 masked stages + 10 final half-swap + 7 terminal),
-- which exceeds the frozen v1 limitMaxInstructions = 64. An exact
-- 32-bit reversal cannot fit fewer: bit 0 must travel 31 positions, so
-- all five shared shifts (1+2+4+8+16) are required, each stage needs its
-- 12 ops (no dup: store plus two loads, two counts, two shifts, two
-- masks, two ands, one or), and the 13-op bank prologue/epilogue are
-- fixed by the canonical templates. validatePlan therefore refuses the
-- built plan until the cap is amended. The projector keeps the
-- seam-compliant validate-then-return shape; buildWordBitReverseWidePlan
-- is exposed so checks can exercise the lowering meanwhile.
module WordBitReverseWide (projectWordBitReverseWidePlan, buildWordBitReverseWidePlan) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV12)
import PlanModel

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

-- The original wide primop only. Narrower and wider reversals refuse.
originalWide :: String -> Either String ()
originalWide "bitReverse32#" = Right ()
originalWide _ = Left "only the original wide bitReverse32# is admitted"

-- Canonical RIGHT term first. The first stage removes all high input bits.
-- Each intermediate stage stores back slot2; the final half-swap stores4.
-- Its unmasked right term relies on the established low-width invariant.
reverseCode :: [Op]
reverseCode =
  let stages = [(1,1431655765),(2,858993459),(4,252645135),(8,16711935)]
      stage (count, mask) =
        [OLLoad 2,OLdcInt count,OLUShr,OLdcLong mask,OLAnd,
         OLLoad 2,OLdcLong mask,OLAnd,OLdcInt count,OLShl,OLOr,OLStore 2]
  in concatMap stage stages ++
       [OLLoad 2,OLdcInt 16,OLUShr,OLLoad 2,OLdcLong 65535,
        OLAnd,OLdcInt 16,OLShl,OLOr,OLStore 4]

-- Pure build without plan validation, so checks can exercise the exact
-- lowering while the frozen instruction cap refuses admission.
buildWordBitReverseWidePlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
buildWordBitReverseWidePlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV12 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  (formal, body) <- case rhs of
    AstClosure "reentrant" ccs [] [argument] expression (Just [AstRep "word"]) Nothing
      | elem ccs ["current", "dont-care"] -> do
          valueIdentity False (binderIdent argument)
          unless (binderReps argument == [AstRep "word"] && binderExported argument == Nothing)
            (Left "formal representation/export differs")
          Right (binderIdent argument, expression)
    _ -> Left "expected a closed nonprofiling reentrant unary Word closure without dead_end"
  case body of
    AstOp (PrimOp name) [AstVar ident] [AstRep "word"] Nothing -> do
      _ <- originalWide name
      valueIdentity False ident
      unless (ident == formal) (Left "bit-reverse complete formal differs")
    _ -> Left "body must be one original direct wide bit reversal of its formal"
  let code = [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2]
        ++ reverseCode
        ++ [OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong] code admission
  Right plan

projectWordBitReverseWidePlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWordBitReverseWidePlan wanted method docHash sourceHash doc = do
  plan <- buildWordBitReverseWidePlan wanted method docHash sourceHash doc
  validatePlan plan
  Right plan
