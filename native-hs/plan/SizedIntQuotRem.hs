-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Direct signed Int8#/Int16#/Int32# quot/rem over existing v1.13 ops.
-- Caller prerequisites: complete pinned-jvm64 canonical/schema/header/semantic
-- validation, source/document hashes and the compiler-recorded MethodSpec.
-- Hash assertions here are not an independent freshness or validation proof.
-- Only closed reentrant binary workers and complete local formal identities
-- are admitted. Operand order, including reversed/repeated formals, is kept.
--
-- The existing SizedFamily ABI stores canonical sign-extended narrow values
-- in the LONG bank. EmitterSupport.narrow(bits,true) establishes the result
-- using (x << (64-bits)) >> (64-bits); existing Int8Arithmetic and
-- Int1632Arithmetic spell that same operation in native plans. This gate
-- uses that existing ABI and spells its normalization on both loaded inputs
-- and the result. Quotient is exactly 64 ops, remainder 60: unchanged cap.
-- Signed magnitudes use the existing ludiv/lurem and v1.2 LONG vocabulary;
-- there is no new operation, carrier, ABI, runtime helper or safepoint.
-- Raw zero and minimum-width/-1 are excluded from the defined-result oracle;
-- no native behavior at those raw boundaries is qualified by this source.
-- Pin GHC 2c2ebfa8 primops.txt.pp:298/303,409/414,519/524; Export.hs:439-441
-- emits the distinct int8/int16/int32 reps. Capture/native/JAR runs are UNRUN.
module SizedIntQuotRem (projectSizedIntQuotRemPlan) where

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
-- Preserve complete identities and reject ambiguity instead of a prefix.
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

projectSizedIntQuotRemPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectSizedIntQuotRemPlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admissionV12 <- emitAdmissionV12 worker docHash sourceHash
  let admission = admissionV12 {aGate = planGateV113}
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (msOwner method == "hs/" ++ wwUnit wanted ++ "/"
      ++ map (\c -> if c == '.' then '/' else c) (wwModule wanted))
    (Left "method owner differs from exact worker unit/module law")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  (first, second, rep, body) <- case rhs of
    AstClosure "reentrant" ccs [] [firstBinder, secondBinder] expression (Just [AstRep rep]) Nothing
      | elem ccs ["current", "dont-care"] && rep `elem` ["int8", "int16", "int32"] -> do
          unless (binderReps firstBinder == [AstRep rep] && binderExported firstBinder == Nothing)
            (Left "first formal representation/export differs")
          unless (binderReps secondBinder == [AstRep rep] && binderExported secondBinder == Nothing)
            (Left "second formal representation/export differs")
          valueIdentity False (binderIdent firstBinder)
          valueIdentity False (binderIdent secondBinder)
          unless (binderIdent firstBinder /= binderIdent secondBinder)
            (Left "formal identities must be distinct")
          Right (binderIdent firstBinder, binderIdent secondBinder, rep, expression)
    _ -> Left "expected a closed nonprofiling reentrant binary sized-signed closure without dead_end"
  (physical, width, dividendBank, divisorBank) <- case body of
    AstOp (PrimOp name) [AstVar dividend, AstVar divisor] [AstRep result] Nothing
      | result == rep -> do
        valueIdentity False dividend
        valueIdentity False divisor
        unless (dividend == first || dividend == second)
          (Left "dividend is not a complete formal identity")
        unless (divisor == first || divisor == second)
          (Left "divisor is not a complete formal identity")
        (physical, width) <- case (name, rep) of
          ("quotInt8#", "int8") -> Right (OLUDiv, 8)
          ("remInt8#", "int8") -> Right (OLURem, 8)
          ("quotInt16#", "int16") -> Right (OLUDiv, 16)
          ("remInt16#", "int16") -> Right (OLURem, 16)
          ("quotInt32#", "int32") -> Right (OLUDiv, 32)
          ("remInt32#", "int32") -> Right (OLURem, 32)
          _ -> Left "primop must match the exact signed width"
        let bankOf ident = if ident == first then 0 else 1
        Right (physical, width, bankOf dividend, bankOf divisor)
    _ -> Left "body must be one direct matching sized signed quot/rem of its formals"
  let shift = 64 - width
      readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad,
         OLdcInt shift, OLShl, OLdcInt shift, OLShr, OLStore target]
      -- Sign masks are arithmetic-shifted bit patterns. Magnitude arithmetic
      -- wraps in LONG; each narrow minimum has positive magnitude 2^(N-1).
      -- Only quotient restores sx xor sy; remainder restores sx.
      signMasks = [OLLoad 2, OLdcInt 63, OLShr, OLStore 6,
                   OLLoad 4, OLdcInt 63, OLShr, OLStore 8]
      magnitudes = [OLLoad 2, OLLoad 6, OLXor, OLLoad 6, OLSub, OLStore 2,
                    OLLoad 4, OLLoad 8, OLXor, OLLoad 8, OLSub, OLStore 4]
      resultSign = if physical == OLUDiv
        then [OLLoad 6, OLLoad 8, OLXor, OLStore 6]
        else []
      code = [OLabel "entry" [0, 1]]
        ++ readBank dividendBank 2 ++ readBank divisorBank 4
        ++ signMasks ++ magnitudes
        ++ [OLLoad 2, OLLoad 4, physical, OLStore 10]
        ++ resultSign
        ++ [OLLoad 10, OLLoad 6, OLXor, OLLoad 6, OLSub,
            OLdcInt shift, OLShl, OLdcInt shift, OLShr, OLStore 10]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 10, OLAStore, OLdcInt 2, OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl slot 2 TyLong | slot <- [2, 4, 6, 8, 10]]
        code admission
  validatePlan plan
  Right plan
