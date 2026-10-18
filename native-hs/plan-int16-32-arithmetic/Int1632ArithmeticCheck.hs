-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure admission and physical LONG-bank model checks for the six
-- signed Int16#/Int32# arithmetic primops. Documents here are synthetic
-- contract inputs, not captured frontend exports or native-oracle output.
--
-- Future focused build: pinned GHC 9.14 with -Wall -Werror -threaded
-- -rtsopts over this module and its existing plan/JSTG dependencies.
-- GHC, fresh frontend capture, native oracle and JVM/JAR execution are UNRUN.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Int (Int64)
import Int1632Arithmetic (projectInt1632ArithmeticPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)

data Lane = Lane
  { laneLabel :: String
  , laneWorker :: String
  , laneOpName :: String
  , laneRep :: String
  , laneBits :: Int
  , laneOp :: Op
  , laneReference :: Integer -> Integer -> Integer
  }

lanes :: [Lane]
lanes =
  [ Lane "plus-int16" "rawPlusInt16" "plusInt16#" "int16" 16 OLAdd (+)
  , Lane "sub-int16" "rawSubInt16" "subInt16#" "int16" 16 OLSub (-)
  , Lane "times-int16" "rawTimesInt16" "timesInt16#" "int16" 16 OLMul (*)
  , Lane "plus-int32" "rawPlusInt32" "plusInt32#" "int32" 32 OLAdd (+)
  , Lane "sub-int32" "rawSubInt32" "subInt32#" "int32" 32 OLSub (-)
  , Lane "times-int32" "rawTimesInt32" "timesInt32#" "int32" 32 OLMul (*)
  ]

workerFor :: Lane -> WantedWorker
workerFor lane = WantedWorker "main" "Main" (laneWorker lane) "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [ ("entity", JStr "binding"), ("name", JStr name)
  , ("ns", JStr "v"), ("ord", JNum ordinal)
  ]

formalA, formalB, global :: JVal
formalA = local "left" "0"
formalB = local "right" "1"
global = JObj
  [ ("entity", JStr "binding"), ("module", JStr "Main")
  , ("name", JStr "worker-placeholder"), ("ns", JStr "v")
  , ("unit", JStr "main")
  ]

var :: JVal -> JVal
var identity = JObj [("var", identity)]

arg :: String -> JVal -> JVal
arg rawRep identity = JObj
  [("id", identity), ("reps", JArr [JStr rawRep])]

entry :: Lane -> String -> String -> String -> String -> [JVal] -> JVal
entry lane opKind opName rhsRep resultRep operands =
  let bindingId = case global of
        JObj fields -> JObj
          [(key, if key == "name" then JStr (laneWorker lane) else value)
          | (key, value) <- fields]
        _ -> global
  in JObj
    [ ("binder", JObj
        [("exported", JBool True), ("id", bindingId), ("reps", JArr [JStr "lifted"])])
    , ("rhs", JObj
        [ ("args", JArr [arg rhsRep formalA, arg rhsRep formalB])
        , ("body", JObj
            [ ("args", JArr operands), ("e", JStr "op")
            , ("op", JObj [("k", JStr opKind), ("name", JStr opName)])
            , ("result_reps", JArr [JStr resultRep])
            ])
        , ("ccs", JStr "unused"), ("free", JArr [])
        , ("kind", JStr "closure"), ("type_reps", JArr [JStr rhsRep])
        , ("update", JStr "reentrant")
        ])
    ]

documentWith :: Lane -> String -> String -> String -> [JVal] -> JVal
documentWith lane opKind opName rawRep operands = JObj
  [("bindings", JArr [entry lane opKind opName rawRep rawRep operands])]

document :: Lane -> JVal
document lane = documentWith lane "primop" (laneOpName lane) (laneRep lane)
  [var formalA, var formalB]

project :: Lane -> JVal -> Either String Plan
project lane = projectInt1632ArithmeticPlan (workerFor lane) method docHash sourceHash

readBank :: Integer -> Int -> [Op]
readBank index target =
  [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]

expectedCode :: Lane -> [Op]
expectedCode lane =
  let shift = toInteger (64 - laneBits lane)
  in [OLabel "entry" [0, 1]]
      ++ readBank 0 2 ++ readBank 1 4
      ++ [OLLoad 2, OLLoad 4, laneOp lane,
          OLdcInt shift, OLShl, OLdcInt shift, OLShr, OLStore 6]
      ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right decoded -> decoded == plan && validatePlan decoded == Right ()

accepted :: Lane -> JVal -> (Plan -> Bool) -> Bool
accepted lane doc predicate = case project lane doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

signedResult :: Int -> Integer -> Integer
signedResult bits value =
  let modulus = 2 ^ bits
      unsigned = value `mod` modulus
      sign = 2 ^ (bits - 1)
  in if unsigned >= sign then unsigned - modulus else unsigned

physicalInputs :: Int -> [Int64]
physicalInputs bits = map fromInteger
  [0, 1, -1, 2, -2, 7, -7, maximumValue, minimumValue,
   maximumValue - 1, minimumValue + 1, 2 ^ (bits - 2)]
  where
    maximumValue = 2 ^ (bits - 1) - 1
    minimumValue = negate (2 ^ (bits - 1))

data Value = Fiber | Bank | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan left right = go (pCode plan) [] [] (left, right)
  where
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int64, Int64)
      -> Either String (Int64, Int64)
    go (OLabel _ _ : rest) stack locals banks = go rest stack locals banks
    go (OALoad 1 : rest) stack locals banks = go rest (Fiber : stack) locals banks
    go (OGetField : rest) (Fiber : stack) locals banks = go rest (Bank : stack) locals banks
    go (OLdcInt n : rest) stack locals banks = go rest (Small n : stack) locals banks
    go (OLALoad : rest) (Small 0 : Bank : stack) locals (a, b) =
      go rest (Wide a : stack) locals (a, b)
    go (OLALoad : rest) (Small 1 : Bank : stack) locals (a, b) =
      go rest (Wide b : stack) locals (a, b)
    go (OLStore slot : rest) (Wide n : stack) locals banks =
      go rest stack ((slot, n) : filter ((/= slot) . fst) locals) banks
    go (OLLoad slot : rest) stack locals banks = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just n -> go rest (Wide n : stack) locals banks
    go (OLAdd : rest) (Wide r : Wide l : stack) locals banks = go rest (Wide (l + r) : stack) locals banks
    go (OLSub : rest) (Wide r : Wide l : stack) locals banks = go rest (Wide (l - r) : stack) locals banks
    go (OLMul : rest) (Wide r : Wide l : stack) locals banks = go rest (Wide (l * r) : stack) locals banks
    go (OLShl : rest) (Small n : Wide l : stack) locals banks
      | n >= 0 && n <= 63 = go rest (Wide (shiftL l (fromInteger n)) : stack) locals banks
    go (OLShr : rest) (Small n : Wide l : stack) locals banks
      | n >= 0 && n <= 63 = go rest (Wide (shiftR l (fromInteger n)) : stack) locals banks
    go (OLAStore : rest) (Wide n : Small 0 : Bank : stack) locals (_, other) =
      go rest stack locals (n, other)
    go [OIReturn] [Small 2] _ banks = Right banks
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

modelInputs :: [(Lane, Int64, Int64)]
modelInputs =
  [(lane, left, right)
  | lane <- lanes
  , left <- physicalInputs (laneBits lane)
  , right <- physicalInputs (laneBits lane)]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ (laneLabel lane ++ ": exact physical plan and v1.2 admission"
    , accepted lane (document lane) (\plan ->
        pCode plan == expectedCode lane
        && length (pCode plan) == 26
        && pWorker plan == WorkerIdent "main" "Main" (laneWorker lane) "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV12
        && pReserved plan == exactReserved
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        && roundTrip plan))
  | lane <- lanes]
  ++ [(laneLabel lane ++ ": physical LONG model versus Integer modulo signed width"
      , accepted lane (document lane) (\plan ->
          runPlan plan left right
            == Right (fromInteger (signedResult (laneBits lane)
                  (laneReference lane (toInteger left) (toInteger right))), right)))
     | (lane, left, right) <- modelInputs]
  ++ [ ("bind-group selection " ++ laneLabel lane
       , accepted lane (JObj [("bindings", JArr [JObj
           [("kind", JStr "bind"), ("rec", JBool False),
            ("binds", JArr [entry lane "primop" (laneOpName lane)
              (laneRep lane) (laneRep lane) [var formalA, var formalB]])]])]) roundTrip)
     | lane <- lanes]

atPath :: [Either String Int] -> JVal -> (JVal -> JVal) -> JVal
atPath [] value change = change value
atPath (Left key : rest) (JObj fields) change =
  JObj [(name, if name == key then atPath rest item change else item) | (name, item) <- fields]
atPath (Right index : rest) (JArr values) change =
  JArr [if i == index then atPath rest item change else item | (i, item) <- zip [0..] values]
atPath _ value _ = value

bindingPath, rhsPath, bodyPath :: [Either String Int]
bindingPath = [Left "bindings", Right 0]
rhsPath = bindingPath ++ [Left "rhs"]
bodyPath = rhsPath ++ [Left "body"]

negativeChecks :: [(String, Bool)]
negativeChecks = concatMap checks lanes
  where
    checks lane =
      let base = document lane
          replaceBodyArgs args = atPath (bodyPath ++ [Left "args"]) base (const args)
          changedOp name = documentWith lane "primop" name (laneRep lane) [var formalA, var formalB]
          changedRep repName = documentWith lane "primop" (laneOpName lane) repName [var formalA, var formalB]
          casesForLane =
            [ ("unknown op refused " ++ laneLabel lane, changedOp "notAnIntOp#")
            , ("foreign op kind refused " ++ laneLabel lane,
                documentWith lane "foreign" (laneOpName lane) (laneRep lane) [var formalA, var formalB])
            , ("wrong input/result reps refused " ++ laneLabel lane,
                changedRep (if laneRep lane == "int16" then "int32" else "int16"))
            , ("reversed ordered operands refused " ++ laneLabel lane,
                replaceBodyArgs (JArr [var formalB, var formalA]))
            , ("repeated operand refused " ++ laneLabel lane,
                replaceBodyArgs (JArr [var formalA, var formalA]))
            , ("literal operand refused " ++ laneLabel lane,
                replaceBodyArgs (JArr [var formalA, JObj [("lit", JObj [])]]))
            , ("wrong result rep refused " ++ laneLabel lane,
                atPath (bodyPath ++ [Left "result_reps"])
                  (documentWith lane "primop" (laneOpName lane) (laneRep lane) [var formalA, var formalB])
                  (const (JArr [JStr "int"])))
            , ("free variable refused " ++ laneLabel lane,
                atPath (rhsPath ++ [Left "free"]) base (const (JArr [formalA])))
            , ("non-reentrant refused " ++ laneLabel lane,
                atPath (rhsPath ++ [Left "update"]) base (const (JStr "updatable")))
            , ("wrong formal rep refused " ++ laneLabel lane,
                atPath (rhsPath ++ [Left "args", Right 0, Left "reps"]) base
                  (const (JArr [JStr (if laneRep lane == "int16" then "int32" else "int16")])))
            , ("duplicate formal identity refused " ++ laneLabel lane,
                atPath (rhsPath ++ [Left "args", Right 1, Left "id"]) base (const formalA))
            ]
      in [(label, refused (project lane candidate)) | (label, candidate) <- casesForLane]
         ++ [("wrong method bank refusal " ++ laneLabel lane,
              refused (projectInt1632ArithmeticPlan (workerFor lane)
                (MethodSpec "hs/main/Main" "b7" 1 0) docHash sourceHash base))]

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

mutationChecks :: [(String, Bool)]
mutationChecks =
  [ (laneLabel lane ++ ": model detects removed signed narrowing"
    , accepted lane (document lane) (\plan ->
        let shift = toInteger (64 - laneBits lane)
            mutated = plan {pCode = filter (`notElem` [OLdcInt shift, OLShl, OLShr]) (pCode plan)}
            (left, right) = case laneOp lane of
              OLAdd -> (2 ^ (laneBits lane - 1) - 1, 1)
              OLSub -> (negate (2 ^ (laneBits lane - 1)), 1)
              _ -> (negate (2 ^ (laneBits lane - 1)), -1)
            expected = signedResult (laneBits lane) (laneReference lane left right)
        in case runPlan mutated (fromInteger left) (fromInteger right) of
             Right (observed, _) -> toInteger observed /= expected
             Left _ -> False))
  | lane <- lanes]
  ++ [ (laneLabel lane ++ ": model detects reversed subtraction loads"
       , accepted lane (document lane) (\plan ->
           let swap (OLLoad 2) = OLLoad 4
               swap (OLLoad 4) = OLLoad 2
               swap op = op
           in case runPlan (plan {pCode = map swap (pCode plan)}) 7 2 of
                Right (observed, _) -> observed /= 5
                Left _ -> False))
     | lane <- filter ((== OLSub) . laneOp) lanes]

allChecks :: [(String, Bool)]
allChecks = positiveChecks ++ negativeChecks ++ mutationChecks

main :: IO ()
main = do
  let failures = [(label, result) | (label, result) <- allChecks, not result]
  mapM_ (putStrLn . ("PASS " ++) . fst) [(label, True) | (label, result) <- allChecks, result]
  mapM_ (putStrLn . ("FAIL " ++) . fst) failures
  if null failures
    then putStrLn ("PASS " ++ show (length allChecks) ++ " pure Int16/Int32 arithmetic checks")
    else exitFailure
