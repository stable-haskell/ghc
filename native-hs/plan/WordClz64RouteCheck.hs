-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused typed-route positive and refusal boundaries for clz64#.
-- Actual source capture and compiler execution remain UNRUN.
module Main (main) where

import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import WordClz64 (projectWordClz64Plan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawClz64" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

global, local :: JVal
global = JObj
  [("entity",JStr "binding"),("unit",JStr "main"),("module",JStr "Main")
  ,("name",JStr "rawClz64"),("ns",JStr "v")]
local = JObj
  [("entity",JStr "binding"),("name",JStr "x"),("ns",JStr "v"),("ord",JNum "0")]

fixtureDoc :: String -> String -> String -> JVal
fixtureDoc operation inputRep resultRep = JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft")
  ,("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr [])
  ,("producer",JNull),("profile",JNull),("requires",JArr [])
  ,("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False)
    ,("binds",JArr [JObj
      [("binder",JObj [("id",global),("reps",JArr [JStr "lifted"]),("exported",JBool True)])
      ,("rhs",JObj [("kind",JStr "closure"),("update",JStr "reentrant")
        ,("ccs",JStr "dont-care"),("free",JArr [])
        ,("args",JArr [JObj [("id",local),("reps",JArr [JStr inputRep])]])
        ,("type_reps",JArr [JStr resultRep])
        ,("body",JObj [("e",JStr "op")
          ,("op",JObj [("k",JStr "primop"),("name",JStr operation)])
          ,("args",JArr [JObj [("var",local)]])
          ,("result_reps",JArr [JStr resultRep])])])]])]])]

outside :: LaneVerdict -> Bool
outside OutsideNativeIR = True
outside _ = False

checks :: [(String, Bool)]
checks =
  [("legacy classifier leaves clz64# outside",
      outside (classifyWorker wanted method docHash sourceHash
        (fixtureDoc "clz64#" "word64" "word")))
  ,("typed route admits the validated v1.4 54-op clz64 plan",
      case readAstDoc (fixtureDoc "clz64#" "word64" "word") of
        Right ast -> case classifyWorkerDoc wanted method docHash sourceHash ast
            (fixtureDoc "clz64#" "word64" "word") of
          UniqueAdmitted plan -> validatePlan plan == Right ()
            && projectWordClz64Plan wanted method docHash sourceHash ast == Right plan
            && pWorker plan == WorkerIdent "main" "Main" "rawClz64" "v"
            && pMethod plan == MethodRef "hs/main/Main" "b7"
            && aGate (pAdmission plan) == planGateV14
            && pReserved plan == exactReserved
            && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
            && length (pCode plan) == 54
            && OLongBitsToDouble `elem` pCode plan
            && ODoubleToRawLongBits `elem` pCode plan
            && ODAdd `elem` pCode plan
          _ -> False
        Left _ -> False)
  ,("wrong primitive or representation stays outside typed route",
      let wrongWidth = fixtureDoc "clz32#" "word64" "word"
          wrongFormal = fixtureDoc "clz64#" "word" "word"
      in all (\source -> case readAstDoc source of
          Right ast -> outside (classifyWorkerDoc wanted method docHash sourceHash ast source)
          Left _ -> False) [wrongWidth, wrongFormal])
  ]

main :: IO ()
main = do
  let failed = [name | (name, ok) <- checks, not ok]
  if null failed
    then putStrLn ("Word64 route boundary checks passed: " ++ show (length checks))
    else mapM_ putStrLn failed >> exitFailure
