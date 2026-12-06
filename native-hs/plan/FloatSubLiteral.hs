-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Separate direct Float#-subtract-literal family under the existing v1.10
-- typed-plan vocabulary. The original FpSubtract v1.4 projector stays
-- two-formal-only and continues to refuse literals.
--
-- The source envelope is one closed, nonprofiling, reentrant unary Float#
-- worker whose direct minusFloat# operands are exactly its formal and one
-- canonical IEEE-754 binary32 raw-bit literal, in either source position.
-- The literal is never parsed through decimal or a host floating type.
-- Ordered subtraction is preserved and never commuted: the sign flip reuses
-- the FpSubtract pattern (flip the subtrahend, then OFAdd). A literal-left
-- worker (lit - x) flips the formal bits right and adds the literal raw
-- bits left; a formal-left worker (x - lit) flips the literal bits.
module FloatSubLiteral (projectFloatSubLiteralPlan) where

import Control.Monad (unless)
import Jstg.Ast
import Jstg.Json (JVal)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV110)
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

-- Scan the complete bounded top list so a duplicate selected worker cannot
-- make this projector depend on input order.
selectWorker :: WantedWorker -> AstDoc -> Either String (AstBinder, AstRhs)
selectWorker wanted doc = do
  (_, found) <- items 65537 Nothing (astItems doc)
  maybe (Left "wanted worker is absent") Right found
  where
    -- One wanted-worker key instead of four per-binder projections and
    -- per-binder 'Just' allocations (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
    wantKey = (Just (wwUnit wanted), Just (wwModule wanted), wwName wanted, wwNs wanted)
    matches binder = let ident = binderIdent binder in
      (identUnit ident, identModule ident, identName ident, identNamespace ident) == wantKey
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

-- | Canonical @b<label>@ spelling in one strict pass: at most eleven
-- characters are examined, with the same verdicts as the old
-- @length@/@take@/@all@/lexicographic multi-pass
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
canonicalMethod :: String -> Bool
canonicalMethod ('b' : digits) = check digits
  where
    check :: String -> Bool
    check [] = False
    check (first : rest)
      | first < '0' || first > '9' = False
      | otherwise = go 1 first rest
    go :: Int -> Char -> String -> Bool
    go count firstChar [] =
      count <= 10 && (count == 1 || firstChar /= '0')
      && (count < 10 || digits <= "2147483647")
    go count firstChar (c : cs)
      | c < '0' || c > '9' = False
      | count + 1 > 10 = False
      | otherwise = go (count + 1) firstChar cs
canonicalMethod _ = False

hexDigit :: Char -> Maybe Integer
hexDigit c
  | c >= '0' && c <= '9' = Just (toInteger (fromEnum c - fromEnum '0'))
  | c >= 'a' && c <= 'f' = Just (toInteger (fromEnum c - fromEnum 'a' + 10))
  | otherwise = Nothing

-- JSTG supplies exactly eight lowercase hex digits. Convert that exact bit
-- pattern to the signed Int32 payload accepted by ldc_int.
-- | Raw Float# bit pattern in one strict pass: the length verdict wins
-- over a bad nibble exactly as the old @length@-first check, and the
-- accumulator stays strict instead of building a lazy @foldl@ chain
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
floatBitsInt32 :: String -> Either String Integer
floatBitsInt32 bits =
  let (count, bad, unsigned) = scan bits 0 False 0
  in if count /= 8
    then Left "Float# literal must have exactly eight hex digits"
    else if bad
      then Left "Float# literal bits must be lowercase hexadecimal"
      else Right (if unsigned >= 2147483648 then unsigned - 4294967296 else unsigned)
  where
    scan :: String -> Int -> Bool -> Integer -> (Int, Bool, Integer)
    scan [] count bad acc = (count, bad, acc)
    scan (digit : rest) count bad acc =
      let count' = count + 1
      in count' `seq` case hexDigit digit of
        Nothing -> scan rest count' True acc
        Just nibble ->
          let acc' = if bad then acc else acc * 16 + nibble
          in acc' `seq` scan rest count' bad acc'

-- Sign-flip a decoded Int32 literal without host floating point: XOR bit 31.
flipInt32 :: Integer -> Integer
flipInt32 literal =
  let unsigned = if literal < 0 then literal + 4294967296 else literal
      flipped = if unsigned >= 2147483648 then unsigned - 2147483648 else unsigned + 2147483648
  in if flipped >= 2147483648 then flipped - 4294967296 else flipped

-- | Project exactly one unary Float# worker with one literal operand.
-- JVal is the original validated JSTG tree; hashes bind its original input
-- bytes but do not prove the source envelope. Ordered subtraction is
-- preserved: a literal-left worker flips the formal bits right and adds the
-- literal raw bits left, while a formal-left worker flips the literal bits.
projectFloatSubLiteralPlan
  :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectFloatSubLiteralPlan wanted method docHash sourceHash raw = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV110 worker docHash sourceHash
  doc <- readAstDoc raw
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
  (literalBits, literalFirst) <- case rhs of
    AstClosure "reentrant" ccs [] [formal] body (Just [AstRep "float"]) Nothing
      | ccs == "current" || ccs == "dont-care" -> do
          valueIdentity False (binderIdent formal)
          unless (binderReps formal == [AstRep "float"] && binderExported formal == Nothing)
            (Left "formal must be one unexported [float] binder")
          case body of
            AstOp (PrimOp "minusFloat#") args [AstRep "float"] Nothing ->
              case args of
                [AstVar ident, AstLitArg (FloatBits bits)] | ident == binderIdent formal ->
                  Right (bits, False)
                [AstLitArg (FloatBits bits), AstVar ident] | ident == binderIdent formal ->
                  Right (bits, True)
                _ -> Left "minusFloat# must use the exact formal and one FloatBits literal"
            _ -> Left "body must be direct minusFloat# with [float] result"
    _ -> Left "expected a closed nonprofiling reentrant unary Float# closure"
  literal <- floatBitsInt32 literalBits
  let flipped = flipInt32 literal
      readBank = [OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
      flipFormal = [OLLoad 2, OLdcLong 2147483648, OLXor, OLStore 2]
      operands = if literalFirst
        then flipFormal ++ [OLdcInt literal, OIntBitsToFloat, OLLoad 2, OL2I, OIntBitsToFloat]
        else [OLLoad 2, OL2I, OIntBitsToFloat, OLdcInt flipped, OIntBitsToFloat]
      -- Single-pass code assembly: one `concat` traversal instead
      -- of a left-nested `(++)` spine
      -- (See Note [B3 Plan Fp Mod Perf]).
      code = concat
        [ [OLabel "entry" [0, 1]]
        , readBank
        , operands
        , [OFAdd, OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 4]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
