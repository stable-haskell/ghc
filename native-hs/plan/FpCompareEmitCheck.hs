-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure emitted-plan checks, not captured Haskell or JVM qualification.
-- The oracle uses host IEEE Float/Double relations on original bit patterns.
-- A separate small physical interpreter executes the emitted op stream;
-- it never calls FpCompare.decide, simulate, truthTable or cascadeFor.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import Data.Word (Word32, Word64)
import FpCompare
  ( FpCmpOp (..), FpCompareSpec (..), FpLane (..), FpRel (..), cmpOpFor )
import FpCompareEmit (emitFpComparePlan)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" ":Main" "rawCompare" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

lanes :: [FpLane]
lanes = [FpFloat, FpDouble]

relations :: [FpRel]
relations = [FpLt, FpLe, FpEq, FpNe, FpGe, FpGt]

operandSlots :: [(Int, Int)]
operandSlots = [(2, 4), (4, 2), (2, 2), (4, 4)]

specFor :: FpLane -> FpRel -> (Int, Int) -> FpCompareSpec
specFor lane predicateRel (left, right) =
  FpCompareSpec lane predicateRel (cmpOpFor lane predicateRel) left right

emit :: FpCompareSpec -> Either String Plan
emit = emitFpComparePlan wanted method docHash sourceHash

-- Original raw word patterns: signed zeros, normals, min subnormals,
-- largest finite values, infinities and both quiet/signaling NaN encodings.
-- The last two Float words discriminate an omitted low-32-bit conversion.
-- No NaN payload preservation/signaling exception claim is made.
floatWords, doubleWords :: [Word64]
floatWords =
  [ 0, 0x80000000, 0x3f800000, 0xbf800000, 0x40000000, 0xc0000000
  , 1, 0x80000001, 0x7f7fffff, 0xff7fffff, 0x7f800000, 0xff800000
  , 0x7fc00001, 0xff800001, 0xdeadbeef00000000, 0xfeedface80000000 ]
doubleWords =
  [ 0, 0x8000000000000000, 0x3ff0000000000000, 0xbff0000000000000
  , 0x4000000000000000, 0xc000000000000000
  , 1, 0x8000000000000001, 0x7fefffffffffffff, 0xffefffffffffffff
  , 0x7ff0000000000000, 0xfff0000000000000
  , 0x7ff8000000000001, 0xfff0000000000001 ]

patterns :: FpLane -> [Word64]
patterns FpFloat = floatWords
patterns FpDouble = doubleWords

-- Independent expected predicate: preserve the source's operand order,
-- including same-formal references. Haskell's IEEE comparisons supply
-- unordered and signed-zero behavior directly, without complement tricks.
reference :: FpCompareSpec -> Word64 -> Word64 -> Integer
reference spec first second = if result then 1 else 0
  where
    at 2 = first
    at _ = second
    left = at (specLeftSlot spec)
    right = at (specRightSlot spec)
    result = case specLane spec of
      FpFloat -> relation (specRel spec)
        (castWord32ToFloat (fromIntegral left)) (castWord32ToFloat (fromIntegral right))
      FpDouble -> relation (specRel spec)
        (castWord64ToDouble left) (castWord64ToDouble right)

relation :: Ord a => FpRel -> a -> a -> Bool
relation FpLt = (<)
relation FpLe = (<=)
relation FpEq = (==)
relation FpNe = (/=)
relation FpGe = (>=)
relation FpGt = (>)

data Value = Long Integer | IntVal Integer | Ref | WordsRef | Single Float | DoubleVal Double
  deriving (Show)

signedWord :: Word64 -> Integer
signedWord word = if word >= 0x8000000000000000
  then toInteger word - 18446744073709551616 else toInteger word

-- Focused interpreter for precisely this producer's operations. Unknown
-- instructions, type mismatches, uninitialized locals and excess work fail.
-- Model validation is tested separately; this is not a replacement verifier.
runPhysical :: Plan -> Word64 -> Word64 -> Either String (Integer, [(Integer, Integer)])
runPhysical plan first second = go (128 :: Int) 0 [] [] [(0, signedWord first), (1, signedWord second)]
  where
    code = pCode plan
    labels = [(name, index) | (index, OLabel name _) <- zip [0 ..] code]
    go fuel pc stack locals banks
      | fuel <= 0 = Left "physical model work exhausted"
      | pc < 0 = Left "negative model pc"
      | otherwise = case drop pc code of
          [] -> Left "physical model fell off method"
          op : _ ->
            let next st ls bs = go (fuel - 1) (pc + 1) st ls bs
                advance st = next st locals banks
                load slot accept = case lookup slot locals of
                  Just value | accept value -> advance (value : stack)
                  _ -> Left "physical model local load mismatch"
                store slot accept = case stack of
                  value : rest | accept value ->
                    next rest ((slot, value) : filter ((/= slot) . fst) locals) banks
                  _ -> Left "physical model local store mismatch"
                jump target rest = case lookup target labels of
                  Just index | null rest -> go (fuel - 1) index rest locals banks
                  _ -> Left "physical model branch target/stack mismatch"
                branch test target = case stack of
                  IntVal value : rest | null rest ->
                    if test value then jump target rest else advance rest
                  _ -> Left "physical model conditional mismatch"
                singleCompare high = case stack of
                  Single right : Single left : rest -> advance (IntVal (comparison high left right) : rest)
                  _ -> Left "physical model single comparison mismatch"
                doubleCompare high = case stack of
                  DoubleVal right : DoubleVal left : rest -> advance (IntVal (comparison high left right) : rest)
                  _ -> Left "physical model double comparison mismatch"
            in case op of
              OLabel _ _ | null stack -> advance stack
              OALoad 1 -> advance (Ref : stack)
              OGetField -> case stack of
                Ref : rest -> advance (WordsRef : rest)
                _ -> Left "physical model getfield mismatch"
              OLdcInt value -> advance (IntVal value : stack)
              OLdcLong value -> advance (Long value : stack)
              OLALoad -> case stack of
                IntVal index : WordsRef : rest -> case lookup index banks of
                  Just value -> advance (Long value : rest)
                  Nothing -> Left "physical model unknown word bank"
                _ -> Left "physical model laload mismatch"
              OLAStore -> case stack of
                Long value : IntVal index : WordsRef : rest ->
                  next rest locals ((index, value) : filter ((/= index) . fst) banks)
                _ -> Left "physical model lastore mismatch"
              OLLoad slot -> load slot isLong
              OILoad slot -> load slot isInt
              OLStore slot -> store slot isLong
              OIStore slot -> store slot isInt
              OL2I -> case stack of
                Long value : rest -> let low = value `mod` 4294967296
                  in advance (IntVal (if low >= 2147483648 then low - 4294967296 else low) : rest)
                _ -> Left "physical model l2i mismatch"
              OIntBitsToFloat -> case stack of
                IntVal value : rest -> advance
                  (Single (castWord32ToFloat (fromInteger value :: Word32)) : rest)
                _ -> Left "physical model int_bits_to_float mismatch"
              OLongBitsToDouble -> case stack of
                Long value : rest -> advance (DoubleVal (castWord64ToDouble (fromInteger value)) : rest)
                _ -> Left "physical model long_bits_to_double mismatch"
              OFCmpG -> singleCompare True
              OFCmpL -> singleCompare False
              ODCmpG -> doubleCompare True
              ODCmpL -> doubleCompare False
              OIfeq target -> branch (== 0) target
              OIflt target -> branch (< 0) target
              OGoto target -> jump target stack
              OIReturn -> case stack of
                [IntVal status] | pc == length code - 1 -> Right (status, banks)
                _ -> Left "physical model return mismatch"
              _ -> Left ("physical model unsupported operation: " ++ show op)
    isLong (Long _) = True
    isLong _ = False
    isInt (IntVal _) = True
    isInt _ = False

comparison :: RealFloat a => Bool -> a -> a -> Integer
comparison high left right
  | isNaN left || isNaN right = if high then 1 else -1
  | left < right = -1
  | left > right = 1
  | otherwise = 0

matches :: FpCompareSpec -> Plan -> Word64 -> Word64 -> Bool
matches spec plan first second = case runPhysical plan first second of
  Right (status, banks) -> status == 2
    && lookup 0 banks == Just (reference spec first second)
    && lookup 1 banks == Just (signedWord second)
    && length banks == 2
  Left _ -> False

semanticChecks :: [(String, Bool)]
semanticChecks =
  [ ("IEEE " ++ show (lane, rel, slots, first, second),
      case planned of Right plan -> matches spec plan first second; Left _ -> False)
  | lane <- lanes, rel <- relations, slots <- operandSlots
  , let spec = specFor lane rel slots, let planned = emit spec
  , first <- patterns lane, second <- patterns lane ]

roundTrip :: Plan -> Either String Plan
roundTrip plan = parseJson (encodePlan plan) >>= decodePlan

refuses :: Either String a -> Bool
refuses (Left reason) = not (null reason)
refuses (Right _) = False

shapeChecks :: [(String, Bool)]
shapeChecks =
  [ ("bound typed codec/layout " ++ show (lane, rel, slots), case emit spec of
      Left _ -> False
      Right plan -> validatePlan plan == Right () && roundTrip plan == Right plan
        && pWorker plan == WorkerIdent "main" ":Main" "rawCompare" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV16
        && pReserved plan == exactReserved
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 1 TyInt, SlotDecl 8 2 TyLong]
        && length (pCode plan) <= 39
        && [name | OLabel name _ <- pCode plan] == ["entry", "fp_false", "fp_true", "fp_join"]
        && length [() | op <- pCode plan, op `elem` [OFCmpG, OFCmpL, ODCmpG, ODCmpL]] == 1
        && reverse (take 7 (reverse (pCode plan)))
           == [OALoad 1, OGetField, OLdcInt 0, OLLoad 8, OLAStore, OLdcInt 2, OIReturn])
  | lane <- lanes, rel <- relations, slots <- operandSlots, let spec = specFor lane rel slots ]

changeFirst :: (Op -> Bool) -> (Op -> Op) -> [Op] -> [Op]
changeFirst _ _ [] = []
changeFirst predicate change (op : rest)
  | predicate op = change op : rest
  | otherwise = op : changeFirst predicate change rest

flipPolarity :: Op -> Op
flipPolarity OFCmpG = OFCmpL
flipPolarity OFCmpL = OFCmpG
flipPolarity ODCmpG = ODCmpL
flipPolarity ODCmpL = ODCmpG
flipPolarity op = op

planChecks :: [(String, Bool)]
planChecks = concat
  [ case emit spec of
      Left _ -> [("required base emits " ++ show (lane, rel), False)]
      Right plan ->
        [ ("old gate raw+typed refusal " ++ show (lane, rel, gate),
            let changed = plan {pAdmission = (pAdmission plan) {aGate = gate}}
            in refuses (validatePlan changed) && refuses (roundTrip changed))
        | gate <- [planGate, planGateV11, planGateV12, planGateV13, planGateV14, planGateV15] ]
        ++ [ ("typed mutation refusal " ++ show (lane, rel, name), refuses (validatePlan changed))
           | (name, changed) <-
             [ ("overlap", plan {pSlots = pSlots plan ++ [SlotDecl 3 2 TyLong]})
             , ("slot bound", plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})
             , ("op bound", plan {pCode = pCode plan ++ replicate 64 (OLdcInt 0)})
             , ("bad owner", plan {pMethod = MethodRef "java/lang/Object" "b7"})
             , ("bad source", plan {pSrcHash = replicate 64 'c'})
             , ("bad document", plan {pDocHash = replicate 64 'c'})
             , ("bad worker", plan {pWorker = WorkerIdent "other" ":Main" "rawCompare" "v"})
             , ("future gate", plan {pAdmission = (pAdmission plan) {aGate = "native-plan-v1.7"}})
             , ("return code", plan {pCode = changeFirst (== OLdcInt 2) (const (OLdcInt 0)) (pCode plan)})
             , ("lost join result", plan {pCode = map loseJoin (pCode plan)})
             , ("wrong compare lane", plan {pCode = map wrongLane (pCode plan)})
             ] ]
        ++ [ ("wrong bank has a witness " ++ show (lane, rel), witness spec
                (plan {pCode = changeFirst (== OLdcInt 0) (const (OLdcInt 1)) (pCode plan)}))
           , ("nonboolean long has a witness " ++ show (lane, rel), witness spec
                (plan {pCode = map nonBoolean (pCode plan)})) ]
        ++ [ ("NaN polarity has a witness " ++ show (lane, rel), witness spec
                (plan {pCode = map flipPolarity (pCode plan)})) | rel `notElem` [FpEq, FpNe] ]
  | lane <- lanes, rel <- relations, let spec = specFor lane rel (2, 4) ]
  where
    witness spec plan = validatePlan plan == Right ()
      && or [not (matches spec plan a b) | a <- patterns (specLane spec), b <- patterns (specLane spec)]
    loseJoin (OLabel "fp_join" _) = OLabel "fp_join" [0, 1, 2, 4, 6]
    loseJoin op = op
    wrongLane OFCmpG = ODCmpG
    wrongLane OFCmpL = ODCmpL
    wrongLane ODCmpG = OFCmpG
    wrongLane ODCmpL = OFCmpL
    wrongLane op = op
    nonBoolean (OLdcLong 1) = OLdcLong 2
    nonBoolean op = op

inputChecks :: [(String, Bool)]
inputChecks =
  [ ("bad cmp/spec " ++ show (lane, rel, operation),
      refuses (emit (candidate {specCmp = operation})))
  | lane <- lanes, rel <- relations, let candidate = specFor lane rel (2, 4)
  , operation <- [FCmpG, FCmpL, DCmpG, DCmpL], operation /= specCmp candidate ]
  ++ [ ("bad operand slot " ++ show (a, b),
         refuses (emit (specFor FpFloat FpLt (a, b))))
     | slot <- [-1, 0, 1, 3, 5, 6, 16, maxBound :: Int], (a, b) <- [(slot, 4), (2, slot)] ]
  ++ [ ("bad method " ++ show target,
         refuses (emitFpComparePlan wanted target docHash sourceHash base))
     | target <- [method {msBankX = 1}, method {msBankY = 0}, method {msBankY = 2}
                 , method {msOwner = "Object"}]
                 ++ [method {msName = name} | name <- ["", "b", "b00", "b01", "b-1", "b2147483648", "b١", "f7"]] ]
  ++ [ ("bad wanted identity " ++ show want,
         refuses (emitFpComparePlan want method docHash sourceHash base))
     | want <- [wanted {wwUnit = ""}, wanted {wwModule = ""}, wanted {wwName = ""}
               , wanted {wwNs = ""}, wanted {wwNs = "f"}, wanted {wwNs = "d"}] ]
  ++ [ ("bad hash " ++ show (d, s), refuses (emitFpComparePlan wanted method d s base))
     | invalid <- ["", "0", replicate 63 'a', replicate 65 'a', replicate 64 'g']
     , (d, s) <- [(invalid, sourceHash), (docHash, invalid)] ]
  ++ [ ("bounded method accepted " ++ name,
         case emitFpComparePlan wanted (method {msName = name}) docHash sourceHash base of
           Right plan -> validatePlan plan == Right (); Left _ -> False)
     | name <- ["b0", "b2147483647"] ]
  ++ [ ("exact op wire " ++ show operation,
         case emit spec of
           Right plan -> ("\"op\":\"" ++ wire ++ "\"") `isInfixOf` encodePlan plan
           Left _ -> False)
     | (spec, operation, wire) <-
       [ (specFor FpFloat FpLt (2, 4), FCmpG, "fcmpg")
       , (specFor FpFloat FpGt (2, 4), FCmpL, "fcmpl")
       , (specFor FpDouble FpLt (2, 4), DCmpG, "dcmpg")
       , (specFor FpDouble FpGt (2, 4), DCmpL, "dcmpl") ] ]
  where
    base = specFor FpFloat FpLt (2, 4)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = semanticChecks ++ shapeChecks ++ planChecks ++ inputChecks
      failed = [name | (name, False) <- checks]
  mapM_ (putStrLn . ("FAIL " ++)) failed
  unless (null failed) exitFailure
  putStrLn ("FpCompareEmit checks passed: " ++ show (length checks)
    ++ " (IEEE physical cases " ++ show (length semanticChecks) ++ ")")
