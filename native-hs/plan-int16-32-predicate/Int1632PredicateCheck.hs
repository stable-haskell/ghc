-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure source-admission and physical-plan checks for direct Int16#/Int32#
-- predicates. Synthetic documents are not frontend captures or native/JVM
-- evidence. GHC, capture, native, and JVM execution are UNRUN.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-int16-32-predicate, plan-model, jstg-reader, jstg-lowerer,
-- worker-encoder. Use the existing bounded qualifier.
module Main (main) where

import Data.List (elemIndex)
import Int1632Predicate (projectInt1632PredicatePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

data Case = Case
  { opName :: String
  , inputRep :: String
  , loads :: [Op]
  , branchName :: String
  , takenValue :: Integer
  , fallValue :: Integer
  }

cases :: [Case]
cases =
  [ Case "eqInt16#" "int16" [OLLoad 2, OLLoad 4] "ifeq" 1 0
  , Case "neInt16#" "int16" [OLLoad 2, OLLoad 4] "ifeq" 0 1
  , Case "ltInt16#" "int16" [OLLoad 2, OLLoad 4] "iflt" 1 0
  , Case "leInt16#" "int16" [OLLoad 4, OLLoad 2] "iflt" 0 1
  , Case "gtInt16#" "int16" [OLLoad 4, OLLoad 2] "iflt" 1 0
  , Case "geInt16#" "int16" [OLLoad 2, OLLoad 4] "iflt" 0 1
  , Case "eqInt32#" "int32" [OLLoad 2, OLLoad 4] "ifeq" 1 0
  , Case "neInt32#" "int32" [OLLoad 2, OLLoad 4] "ifeq" 0 1
  , Case "ltInt32#" "int32" [OLLoad 2, OLLoad 4] "iflt" 1 0
  , Case "leInt32#" "int32" [OLLoad 4, OLLoad 2] "iflt" 0 1
  , Case "gtInt32#" "int32" [OLLoad 4, OLLoad 2] "iflt" 1 0
  , Case "geInt32#" "int32" [OLLoad 2, OLLoad 4] "iflt" 0 1
  ]

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawPredicate" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

first, second, global :: JVal
first = local "left" "0"
second = local "right" "1"
global = JObj
  [("entity", JStr "binding"), ("module", JStr "Main"), ("name", JStr "rawPredicate"),
   ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

arg :: String -> JVal -> JVal
arg rep ident = JObj [("id", ident), ("reps", JArr [JStr rep])]

entry :: String -> String -> [JVal] -> JVal
entry rep operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj
      [("args", JArr [arg rep first, arg rep second])
      ,("body", JObj [("args", JArr operands), ("e", JStr "op")
          ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
          ,("result_reps", JArr [JStr "int"])])
      ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
      ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

document :: String -> String -> [JVal] -> JVal
document rep operation operands = JObj [("bindings", JArr [entry rep operation operands])]

projectWith :: String -> String -> JVal -> Either String Plan
projectWith dh sh doc = projectInt1632PredicatePlan wanted method dh sh doc

projectCase :: Case -> Either String Plan
projectCase c = projectWith docHash sourceHash
  (document (inputRep c) (opName c) [var first, var second])

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: Case -> (Plan -> Bool) -> Bool
accepted c predicate = case projectCase c of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

branch :: String -> String -> Op
branch "ifeq" = OIfeq
branch "iflt" = OIflt
branch _ = const (OGoto "invalid")

expectedCode :: Case -> [Op]
expectedCode c =
  [OLabel "entry" [0, 1]
  ,OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  ,OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4]
  ++ loads c
  ++ [OLCmp, branch (branchName c) "predicate_taken", OLdcLong (fallValue c), OLStore 6
     ,OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2, 4]
     ,OLdcLong (takenValue c), OLStore 6, OLabel "predicate_join" [0, 1, 2, 4, 6]
     ,OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [(opName c ++ " formal [" ++ inputRep c ++ "] / result [int] and v1 plan",
    accepted c (\plan -> pCode plan == expectedCode c && length (pCode plan) == 29
      && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
      && pReserved plan == exactReserved
      && pWorker plan == WorkerIdent "main" "Main" "rawPredicate" "v"
      && pMethod plan == MethodRef "hs/main/Main" "b7"
      && pDocHash plan == docHash && pSrcHash plan == sourceHash
      && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate
      && roundTrip plan))
  | c <- cases]
  ++ [("uppercase hexadecimal hash remains valid", case projectWith (replicate 64 'A') sourceHash
        (document "int16" "ltInt16#" [var first, var second]) of
       Right plan -> pDocHash plan == replicate 64 'A'
       Left _ -> False)]

-- Interpret the emitted lcmp/conditional/constant sequence for sign-extended
-- LONG inputs; compare it independently with signed source-width semantics.
physicalResult :: Plan -> Integer -> Integer -> Maybe Integer
physicalResult plan left right = do
  cmpIndex <- elemIndex OLCmp (pCode plan)
  (leftSlot, rightSlot) <- case take 2 (drop (cmpIndex - 2) (pCode plan)) of
    [OLLoad a, OLLoad b] -> Just (a, b)
    _ -> Nothing
  let valueFor slot | slot == 2 = left
                    | slot == 4 = right
                    | otherwise = 0
      comparison = compare (valueFor leftSlot) (valueFor rightSlot)
  case drop (cmpIndex + 1) (pCode plan) of
    branchOp : OLdcLong fall : OLStore 6 : OGoto _ : OLabel "predicate_taken" _
      : OLdcLong taken : OLStore 6 : _ -> do
        isTaken <- case branchOp of
          OIflt "predicate_taken" -> Just (comparison == LT)
          OIfeq "predicate_taken" -> Just (comparison == EQ)
          _ -> Nothing
        Just (if isTaken then taken else fall)
    _ -> Nothing

relationResult :: String -> Integer -> Integer -> Integer
relationResult name x y =
  let yes = case name of
        "eqInt16#" -> x == y
        "eqInt32#" -> x == y
        "neInt16#" -> x /= y
        "neInt32#" -> x /= y
        "ltInt16#" -> x < y
        "ltInt32#" -> x < y
        "leInt16#" -> x <= y
        "leInt32#" -> x <= y
        "gtInt16#" -> x > y
        "gtInt32#" -> x > y
        "geInt16#" -> x >= y
        "geInt32#" -> x >= y
        _ -> False
  in if yes then 1 else 0

widthCases :: String -> [Integer]
widthCases "int16" = [-32768, -32767, -1, 0, 1, 32766, 32767]
widthCases _ = [-2147483648, -2147483647, -1, 0, 1, 2147483646, 2147483647]

modelChecks :: [(String, Bool)]
modelChecks =
  [(opName c ++ " signed Integer vs emitted LONG comparison model",
    case projectCase c of
      Left _ -> False
      Right plan -> all (\(x, y) -> physicalResult plan x y == Just (relationResult (opName c) x y))
        [(x, y) | x <- widthCases (inputRep c), y <- widthCases (inputRep c)])
  | c <- cases]

data Step = Key String | Index Int

modify :: [Step] -> (JVal -> JVal) -> JVal -> JVal
modify [] change value = change value
modify (Key name : rest) change (JObj fields) = JObj
  [(key, if key == name then modify rest change value else value) | (key, value) <- fields]
modify (Index index : rest) change (JArr values) = JArr
  [if i == index then modify rest change value else value | (i, value) <- zip [0 ..] values]
modify _ _ value = value

set :: [Step] -> JVal -> JVal -> JVal
set path value = modify path (const value)

rhsPath, bodyPath, formalsPath, closureRepPath, resultRepPath :: [Step]
rhsPath = [Key "bindings", Index 0, Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalsPath = rhsPath ++ [Key "args"]
closureRepPath = rhsPath ++ [Key "type_reps"]
resultRepPath = bodyPath ++ [Key "result_reps"]

wrongClosureResult :: Case -> Bool
wrongClosureResult c = refused (projectWith docHash sourceHash
  (set closureRepPath (JArr [JStr (inputRep c)])
    (document (inputRep c) (opName c) [var first, var second])))

wrongOpResult :: Case -> Bool
wrongOpResult c = refused (projectWith docHash sourceHash
  (set resultRepPath (JArr [JStr (inputRep c)])
    (document (inputRep c) (opName c) [var first, var second])))

rejectDoc :: String -> String -> [JVal] -> Bool
rejectDoc rep operation operands = refused (projectWith docHash sourceHash
  (document rep operation operands))

rejectSet :: [Step] -> JVal -> String -> String -> [JVal] -> Bool
rejectSet path value rep operation operands = refused (projectWith docHash sourceHash
  (set path value (document rep operation operands)))

refusalChecks :: [(String, Bool)]
refusalChecks =
  [(opName c ++ " rejects closure result rep mistaken for argument rep", wrongClosureResult c) | c <- cases]
  ++ [(opName c ++ " rejects non-Int# primop result rep", wrongOpResult c) | c <- cases]
  ++ [(opName c ++ " rejects mismatched formal width", refused (projectWith docHash sourceHash
      (set (formalsPath ++ [Index 0, Key "reps"]) (JArr [JStr otherRep])
        (document (inputRep c) (opName c) [var first, var second]))))
     | c <- cases, let otherRep = if inputRep c == "int16" then "int32" else "int16"]
  ++ [ ("unsupported Word16 operation", rejectDoc "int16" "ltWord16#" [var first, var second])
     , ("wrong selected full binder identity", refused (projectWith docHash sourceHash
         (set [Key "bindings", Index 0, Key "binder", Key "id", Key "unit"] (JStr "other")
           (document "int16" "eqInt16#" [var first, var second]))))
     , ("qualified local operand identity", rejectDoc "int16" "eqInt16#"
         [var (JObj [("entity", JStr "binding"), ("module", JStr "Main"),
           ("name", JStr "left"), ("ns", JStr "v"), ("ord", JNum "0"), ("unit", JStr "main")]), var second])
     , ("reversed original operand order", rejectDoc "int16" "ltInt16#" [var second, var first])
     , ("repeated operand identity", rejectDoc "int16" "eqInt16#" [var first, var first])
     , ("repeated formal identity", rejectSet (formalsPath ++ [Index 1, Key "id"]) first
         "int16" "eqInt16#" [var first, var second])
     , ("foreign full operand identity", rejectDoc "int16" "eqInt16#"
         [var (local "left" "8"), var second])
     , ("case expression", rejectSet (bodyPath ++ [Key "e"]) (JStr "case")
         "int16" "eqInt16#" [var first, var second])
     , ("free variable capture", rejectSet (rhsPath ++ [Key "free"])
         (JArr [var (local "captured" "2")]) "int16" "eqInt16#" [var first, var second])
     , ("non-primop body", rejectSet (bodyPath ++ [Key "op", Key "k"]) (JStr "foreign")
         "int16" "eqInt16#" [var first, var second])
     , ("bad document hash", refused (projectWith (replicate 64 'z') sourceHash
         (document "int16" "eqInt16#" [var first, var second])))
     , ("bad source hash", refused (projectWith docHash "bad"
         (document "int16" "eqInt16#" [var first, var second])))
     , ("wrong bank mapping", refused (projectInt1632PredicatePlan wanted (method {msBankY = 0})
         docHash sourceHash (document "int16" "eqInt16#" [var first, var second])))]

allChecks :: [(String, Bool)]
allChecks = positiveChecks ++ modelChecks ++ refusalChecks

main :: IO ()
main = do
  let failures = [name | (name, okay) <- allChecks, not okay]
  if null failures
    then putStrLn ("Int1632PredicateCheck: " ++ show (length allChecks) ++ " checks passed")
    else do
      mapM_ (hPutStrLn stderr . ("FAIL: " ++)) failures
      exitFailure
