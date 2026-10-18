-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure checks for direct Int8# comparison admission and lowering.
-- Synthetic docs test the projector only; they are not frontend captures or
-- native/JVM semantic evidence. The six fixture Main.hs files are intended
-- for later fresh pinned-GHC/native/JAR differential qualification.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-int8-predicate, plan-model, jstg-reader, jstg-lowerer,
-- worker-encoder. Compile/run only under the established bounded qualifier.
-- GHC, capture, native, and JVM execution are UNRUN for this source slice.
module Main (main) where

import Data.List (elemIndex)
import Int8Predicate (projectInt8PredicatePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawLtInt8" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

first, second, global :: JVal
first = local "x" "0"
second = local "y" "1"
global = JObj
  [("entity", JStr "binding"), ("module", JStr "Main"), ("name", JStr "rawLtInt8"),
   ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

arg :: String -> JVal -> JVal
arg rep ident = JObj [("id", ident), ("reps", JArr [JStr rep])]

entry :: String -> [JVal] -> JVal
entry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj
      [("args", JArr [arg "int8" first, arg "int8" second])
      ,("body", JObj [("args", JArr operands), ("e", JStr "op")
          ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
          ,("result_reps", JArr [JStr "int"])])
      ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
      ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document operation operands = JObj [("bindings", JArr [entry operation operands])]

base :: JVal
base = document "ltInt8#" [var first, var second]

project :: JVal -> Either String Plan
project = projectInt8PredicatePlan wanted method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: String -> [JVal] -> (Plan -> Bool) -> Bool
accepted operation operands predicate = case project (document operation operands) of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

expectedCode :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
expectedCode loads branch taken fall =
  [OLabel "entry" [0, 1]
  ,OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  ,OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4]
  ++ loads
  ++ [OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 6
     ,OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2, 4]
     ,OLdcLong taken, OLStore 6, OLabel "predicate_join" [0, 1, 2, 4, 6]
     ,OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

comparisonCases :: [(String, [Op], String, Integer, Integer)]
comparisonCases =
  [("eqInt8#", [OLLoad 2, OLLoad 4], "ifeq", 1, 0)
  ,("neInt8#", [OLLoad 2, OLLoad 4], "ifeq", 0, 1)
  ,("ltInt8#", [OLLoad 2, OLLoad 4], "iflt", 1, 0)
  ,("leInt8#", [OLLoad 4, OLLoad 2], "iflt", 0, 1)
  ,("gtInt8#", [OLLoad 4, OLLoad 2], "iflt", 1, 0)
  ,("geInt8#", [OLLoad 2, OLLoad 4], "iflt", 0, 1)]

branchOp :: String -> String -> Op
branchOp "ifeq" = OIfeq
branchOp "iflt" = OIflt
branchOp _ = const (OGoto "invalid")

positiveChecks :: [(String, Bool)]
positiveChecks =
  [(name ++ " actual Int# result reps", accepted name [var first, var second]
      (\plan -> pCode plan == expectedCode loads (branchOp branch) taken fall
        && length (pCode plan) == 29 && roundTrip plan))
  | (name, loads, branch, taken, fall) <- comparisonCases]
  ++ [("slots, method, gate and hashes retained", accepted "eqInt8#" [var first, var second]
       (\plan -> pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
         && pReserved plan == exactReserved
         && pWorker plan == WorkerIdent "main" "Main" "rawLtInt8" "v"
         && pMethod plan == MethodRef "hs/main/Main" "b7"
         && pDocHash plan == docHash && pSrcHash plan == sourceHash
         && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     ,("uppercase hexadecimal hash remains accepted", case projectInt8PredicatePlan wanted method
          (replicate 64 'A') sourceHash base of
          Right plan -> pDocHash plan == replicate 64 'A'
          Left _ -> False)]

signed8 :: Integer -> Integer
signed8 value = let low = value `mod` 256 in if low >= 128 then low - 256 else low

reference :: String -> Integer -> Integer -> Integer
reference name left right =
  let x = signed8 left
      y = signed8 right
      yes = case name of
        "eqInt8#" -> x == y
        "neInt8#" -> x /= y
        "ltInt8#" -> x < y
        "leInt8#" -> x <= y
        "gtInt8#" -> x > y
        "geInt8#" -> x >= y
        _ -> False
  in if yes then 1 else 0

-- Interpret the actual emitted lcmp/branch/arm sequence for signed LONG
-- values in the Int8 domain. This is independent of the reference relation.
physicalResult :: Plan -> Integer -> Integer -> Maybe Integer
physicalResult plan left right = do
  cmpIndex <- elemIndex OLCmp (pCode plan)
  (leftSlot, rightSlot) <- case take 2 (drop (cmpIndex - 2) (pCode plan)) of
    [OLLoad a, OLLoad b] -> Just (a, b)
    _ -> Nothing
  let valueFor slot
        | slot == 2 = left
        | slot == 4 = right
        | otherwise = 0
      comparison = compare (valueFor leftSlot) (valueFor rightSlot)
  case drop (cmpIndex + 1) (pCode plan) of
    branch : OLdcLong fall : OLStore 6 : OGoto _ : OLabel "predicate_taken" _
      : OLdcLong taken : OLStore 6 : _ -> do
        target <- case branch of
          OIflt name -> Just (name, comparison == LT)
          OIfeq name -> Just (name, comparison == EQ)
          _ -> Nothing
        case target of
          (name, isTaken) | name == "predicate_taken" -> Just (if isTaken then taken else fall)
          _ -> Nothing
    _ -> Nothing

modelChecks :: [(String, Bool)]
modelChecks =
  [(name ++ " Integer differential", case project (document name [var first, var second]) of
      Left _ -> False
      Right plan -> all (\(left, right) ->
          physicalResult plan left right == Just (reference name left right))
          [(left, right) | left <- [-128 .. 127], right <- [-128 .. 127]])
  | (name, _, _, _, _) <- comparisonCases]

refusalChecks :: [(String, Bool)]
refusalChecks =
  [("unsupported arithmetic op", refused (project (document "plusInt8#" [var first, var second])))
  ,("Word8 predicate", refused (project (document "ltWord8#" [var first, var second])))
  ,("wrong argument rep", refused (project (alterFormalRep "int" base)))
  ,("wrong result rep", refused (project (alterResultRep "int8" base)))
  ,("case body", refused (project (alterBodyTag "case" base)))
  ,("free variable", refused (project (alterFree [var (local "captured" "4")] base)))
  ,("repeated operand identity", refused (project (document "ltInt8#" [var first, var first])))
  ,("duplicate formal identities", refused (project (alterSecondFormalId first base)))
  ,("reversed operand identity order", refused (project (document "ltInt8#" [var second, var first])))
  ,("foreign operand identity", refused (project (document "ltInt8#" [var (local "x" "2"), var second])))
  ,("non-primop", refused (project (alterOpKind "foreign" base)))
  ,("wrong bank mapping", refused (projectInt8PredicatePlan wanted (method {msBankY = 0}) docHash sourceHash base))
  ,("bad document hash", refused (projectInt8PredicatePlan wanted method (replicate 64 'z') sourceHash base))
  ,("bad source hash", refused (projectInt8PredicatePlan wanted method docHash "bad" base))]
  ++ [(name ++ " rejects Int8# closure result rep", refused
        (project (alterClosureResultRep "int8" (document name [var first, var second]))))
     | (name, _, _, _, _) <- comparisonCases]

alterClosureResultRep :: String -> JVal -> JVal
alterClosureResultRep rep (JObj fields) = JObj
  [(key, if key == "bindings" then alterEntryClosureResult value else value) | (key, value) <- fields]
  where
    alterEntryClosureResult (JArr [JObj bindingFields]) = JArr
      [JObj [(key, if key == "rhs" then alterRhsClosureResult value else value) | (key, value) <- bindingFields]]
    alterEntryClosureResult value = value
    alterRhsClosureResult (JObj rhsFields) = JObj
      [(key, if key == "type_reps" then JArr [JStr rep] else value) | (key, value) <- rhsFields]
    alterRhsClosureResult value = value
alterClosureResultRep _ value = value

alterSecondFormalId :: JVal -> JVal -> JVal
alterSecondFormalId newIdent (JObj fields) = JObj
  [(key, if key == "bindings" then updateBindings value else value) | (key, value) <- fields]
  where
    updateBindings (JArr [JObj bindingFields]) = JArr
      [JObj [(key, if key == "rhs" then updateRhs value else value) | (key, value) <- bindingFields]]
    updateBindings value = value
    updateRhs (JObj rhsFields) = JObj
      [(key, if key == "args" then updateArgs value else value) | (key, value) <- rhsFields]
    updateRhs value = value
    updateArgs (JArr [firstArg, JObj secondFields]) = JArr
      [firstArg, JObj [(key, if key == "id" then newIdent else value) | (key, value) <- secondFields]]
    updateArgs value = value
alterSecondFormalId _ value = value

alterOpKind :: String -> JVal -> JVal
alterOpKind kind (JObj fields) = JObj
  [(key, if key == "bindings" then alterEntries kind value else value) | (key, value) <- fields]
alterOpKind _ value = value

alterEntries :: String -> JVal -> JVal
alterEntries kind (JArr [JObj fields]) = JArr
  [JObj [(key, if key == "rhs" then alterBodyOp kind value else value) | (key, value) <- fields]]
alterEntries _ value = value

alterBodyOp :: String -> JVal -> JVal
alterBodyOp kind (JObj fields) = JObj
  [(key, if key == "body" then alterOp kind value else value) | (key, value) <- fields]
alterBodyOp _ value = value

alterOp :: String -> JVal -> JVal
alterOp kind (JObj fields) = JObj
  [(key, if key == "op" then setKind kind value else value) | (key, value) <- fields]
alterOp _ value = value

setKind :: String -> JVal -> JVal
setKind kind (JObj fields) = JObj
  [(key, if key == "k" then JStr kind else value) | (key, value) <- fields]
setKind _ value = value

alterFormalRep :: String -> JVal -> JVal
alterFormalRep rep (JObj fields) = JObj
  [(key, if key == "bindings" then alterFirstFormal rep value else value) | (key, value) <- fields]
alterFormalRep _ value = value

alterFirstFormal :: String -> JVal -> JVal
alterFirstFormal rep (JArr [JObj fields]) = JArr
  [JObj [(key, if key == "rhs" then setRhsFormalRep rep value else value) | (key, value) <- fields]]
alterFirstFormal _ value = value

setRhsFormalRep :: String -> JVal -> JVal
setRhsFormalRep rep (JObj fields) = JObj
  [(key, if key == "args" then setArgRep rep value else value) | (key, value) <- fields]
setRhsFormalRep _ value = value

setArgRep :: String -> JVal -> JVal
setArgRep rep (JArr (JObj firstFields : rest)) = JArr
  (JObj [(key, if key == "reps" then JArr [JStr rep] else value) | (key, value) <- firstFields] : rest)
setArgRep _ value = value

alterResultRep :: String -> JVal -> JVal
alterResultRep rep (JObj fields) = JObj
  [(key, if key == "bindings" then alterEntryResult rep value else value) | (key, value) <- fields]
alterResultRep _ value = value

alterEntryResult :: String -> JVal -> JVal
alterEntryResult rep (JArr [JObj fields]) = JArr
  [JObj [(key, if key == "rhs" then alterRhsResult rep value else value) | (key, value) <- fields]]
alterEntryResult _ value = value

alterRhsResult :: String -> JVal -> JVal
alterRhsResult rep (JObj fields) = JObj
  [(key, if key == "body" then alterBodyResult rep value else value) | (key, value) <- fields]
alterRhsResult _ value = value

alterBodyResult :: String -> JVal -> JVal
alterBodyResult rep (JObj fields) = JObj
  [(key, if key == "result_reps" then JArr [JStr rep] else value) | (key, value) <- fields]
alterBodyResult _ value = value

alterBodyTag :: String -> JVal -> JVal
alterBodyTag tag (JObj fields) = JObj
  [(key, if key == "bindings" then mapBindingTag tag value else value) | (key, value) <- fields]
alterBodyTag _ value = value

mapBindingTag :: String -> JVal -> JVal
mapBindingTag tag (JArr [JObj fields]) = JArr
  [JObj [(key, if key == "rhs" then mapRhsTag tag value else value) | (key, value) <- fields]]
mapBindingTag _ value = value

mapRhsTag :: String -> JVal -> JVal
mapRhsTag tag (JObj fields) = JObj
  [(key, if key == "body" then mapBodyTag tag value else value) | (key, value) <- fields]
mapRhsTag _ value = value

mapBodyTag :: String -> JVal -> JVal
mapBodyTag tag (JObj fields) = JObj
  [(key, if key == "e" then JStr tag else value) | (key, value) <- fields]
mapBodyTag _ value = value

alterFree :: [JVal] -> JVal -> JVal
alterFree values (JObj fields) = JObj
  [(key, if key == "bindings" then alterEntryFree values value else value) | (key, value) <- fields]
alterFree _ value = value

alterEntryFree :: [JVal] -> JVal -> JVal
alterEntryFree values (JArr [JObj fields]) = JArr
  [JObj [(key, if key == "rhs" then alterRhsFree values value else value) | (key, value) <- fields]]
alterEntryFree _ value = value

alterRhsFree :: [JVal] -> JVal -> JVal
alterRhsFree values (JObj fields) = JObj
  [(key, if key == "free" then JArr values else value) | (key, value) <- fields]
alterRhsFree _ value = value

allChecks :: [(String, Bool)]
allChecks = positiveChecks ++ refusalChecks ++ modelChecks

main :: IO ()
main = case filter (not . snd) allChecks of
  [] -> putStrLn ("Int8PredicateCheck: " ++ show (length allChecks) ++ " checks passed")
  failed -> do
    mapM_ (hPutStrLn stderr . fst) failed
    exitFailure
