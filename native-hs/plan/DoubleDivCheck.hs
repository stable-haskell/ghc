-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-envelope and physical-sequence checks for DoubleDiv.
-- Synthetic JSON is a projector check, not captured JSTG or native evidence.
module Main (main) where

import Control.Monad (unless)
import DoubleDiv (projectDoubleDivPlan)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "divD" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

first, second, global :: JVal
first = local "x" "0"
second = local "y" "1"
global = JObj [ ("entity", JStr "binding"), ("module", JStr "Main")
              , ("name", JStr "divD"), ("ns", JStr "v"), ("unit", JStr "main") ]

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

formal :: JVal -> JVal
formal ident = JObj [("id", ident), ("reps", JArr [JStr "double"])]

entry :: String -> [JVal] -> JVal
entry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [formal first, formal second])
    ,("body", JObj [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "double"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "double"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document operation operands = JObj [("bindings", JArr [entry operation operands])]

base :: JVal
base = document "/##" [var first, var second]

data Step = Key String | Index Int

alter :: [Step] -> (JVal -> JVal) -> JVal -> JVal
alter [] change value = change value
alter (Key name : rest) change (JObj fields) = JObj
  [(key, if key == name then alter rest change value else value) | (key, value) <- fields]
alter (Index index : rest) change (JArr values) = JArr
  [if i == index then alter rest change value else value | (i, value) <- zip [0 ..] values]
alter _ _ value = value

put :: String -> JVal -> JVal -> JVal
put name value (JObj fields) = JObj ((name, value) : filter ((/= name) . fst) fields)
put _ _ value = value

rhsPath, bodyPath, operand0Path :: [Step]
rhsPath = [Key "bindings", Index 0, Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
operand0Path = bodyPath ++ [Key "args", Index 0, Key "var"]

physicalCode :: [Op]
physicalCode =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OLLoad 2, OLongBitsToDouble
  , OLLoad 4, OLongBitsToDouble
  , ODDiv, ODoubleToRawLongBits, OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn
  ]

project :: JVal -> Either String Plan
project = projectDoubleDivPlan wanted method docHash sourceHash

refuses :: JVal -> Bool
refuses value = case project value of
  Left reason -> not (null reason)
  Right _ -> False

checks :: [(String, Bool)]
checks =
  [ ("ordered distinct double formals lower exactly", case project base of
      Right plan -> validatePlan plan == Right () && pCode plan == physicalCode
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        && pReserved plan == exactReserved
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV18
      Left _ -> False)
  , ("long-bits-to-double and raw-bits are explicit", case project base of
      Right plan -> OLongBitsToDouble `elem` pCode plan && ODoubleToRawLongBits `elem` pCode plan
      Left _ -> False)
  , ("no i2l in the double path", case project base of
      Right plan -> OI2L `notElem` pCode plan
      Left _ -> False)
  , ("old v1.7 gate refuses the division op", case project base of
      Right plan ->
        let old = (pAdmission plan) { aGate = planGateV17 }
        in case validatePlan (plan { pAdmission = old }) of
          Left _ -> True; Right _ -> False
      Left _ -> False)
  , ("swapped operand identities refuse", refuses (document "/##" [var second, var first]))
  , ("repeated operand identity refuses", refuses (document "/##" [var first, var first]))
  , ("wrong operand identity refuses", refuses (alter operand0Path (const (local "z" "2")) base))
  , ("non-primop refuses", refuses (alter (bodyPath ++ [Key "op", Key "k"]) (const (JStr "foreign")) base))
  , ("phantom divideDouble# refuses", refuses (document "divideDouble#" [var first, var second]))
  , ("different operation refuses", refuses (document "*##" [var first, var second]))
  , ("missing operand refuses", refuses (alter bodyPath (put "args" (JArr [var first])) base))
  , ("extra operand refuses", refuses (alter bodyPath (put "args" (JArr [var first, var second, var first])) base))
  , ("capture refuses", refuses (alter rhsPath (put "free" (JArr [first])) base))
  , ("non-closure refuses", refuses (alter rhsPath (put "kind" (JStr "thunk")) base))
  , ("non-reentrant closure refuses", refuses (alter rhsPath (put "update" (JStr "updatable")) base))
  , ("mixed formal representation refuses", refuses
      (alter (rhsPath ++ [Key "args", Index 0, Key "reps"]) (const (JArr [JStr "word64"])) base))
  , ("mixed worker result representation refuses", refuses
      (alter rhsPath (put "type_reps" (JArr [JStr "float"])) base))
  , ("wrong result representation refuses", refuses
      (alter bodyPath (put "result_reps" (JArr [JStr "float"])) base))
  , ("wrong worker identity refuses", case projectDoubleDivPlan
      (WantedWorker "main" "Main" "other" "v") method docHash sourceHash base of
      Left _ -> True; Right _ -> False)
  , ("wrong bank assignment refuses", case projectDoubleDivPlan wanted
      (MethodSpec "hs/main/Main" "b7" 1 0) docHash sourceHash base of Left _ -> True; Right _ -> False)
  , ("malformed hash refuses", case projectDoubleDivPlan wanted method "bad" sourceHash base of
      Left _ -> True; Right _ -> False)
  , ("malformed source hash refuses", case projectDoubleDivPlan wanted method docHash "A" base of
      Left _ -> True; Right _ -> False)
  , ("non-b-label method refuses", case projectDoubleDivPlan wanted
      (MethodSpec "hs/main/Main" "add" 0 1) docHash sourceHash base of Left _ -> True; Right _ -> False)
  ]

main :: IO ()
main = do
  let failed = [name | (name, False) <- checks]
  unless (null failed) $ do
    mapM_ (putStrLn . ("FAIL: " ++)) failed
    exitFailure
  putStrLn ("DoubleDiv checks passed: " ++ show (length checks))
