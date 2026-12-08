-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Route controls. The typed-positive case is intentionally pending the
-- parent-owned PlanRoute wiring; it asserts the intended admitted plan and
-- does not weaken into an outside result. Actual compiler/capture/native/JAR
-- execution remains UNRUN.
module Main (main) where

import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import WordClz32 (projectWordClz32Plan)
import System.Exit (exitFailure)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawClz32" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

global, local :: JVal
global = JObj
  [("entity",JStr "binding"),("unit",JStr "main"),("module",JStr "Main")
  ,("name",JStr "rawClz32"),("ns",JStr "v")]
local = JObj
  [("entity",JStr "binding"),("name",JStr "x"),("ns",JStr "v"),("ord",JNum "0")]

fixtureDoc :: String -> String -> JVal
fixtureDoc operation resultRep = JObj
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
        ,("args",JArr [JObj [("id",local),("reps",JArr [JStr "word"]) ]])
        ,("type_reps",JArr [JStr resultRep])
        ,("body",JObj [("e",JStr "op")
          ,("op",JObj [("k",JStr "primop"),("name",JStr operation)])
          ,("args",JArr [JObj [("var",local)]])
          ,("result_reps",JArr [JStr resultRep])])])]])]])]

outside :: LaneVerdict -> Bool
outside OutsideNativeIR = True
outside _ = False

checks :: [(String,Bool)]
checks =
  [("raw-only legacy classifier leaves clz32# outside",
      outside (classifyWorker wanted method docHash sourceHash (fixtureDoc "clz32#" "word")))
  ,("typed route admits exactly the validated v1.4 64-op clz32 plan",
      case readAstDoc (fixtureDoc "clz32#" "word") of
        Right ast -> case classifyWorkerDoc wanted method docHash sourceHash ast (fixtureDoc "clz32#" "word") of
          UniqueAdmitted plan -> validatePlan plan == Right ()
            && projectWordClz32Plan wanted method docHash sourceHash ast == Right plan
            && pWorker plan == WorkerIdent "main" "Main" "rawClz32" "v"
            && pMethod plan == MethodRef "hs/main/Main" "b7"
            && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV14
            && pReserved plan == exactReserved
            && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
            && length (pCode plan) == 64
            && OFAdd `elem` pCode plan
            && OIntBitsToFloat `elem` pCode plan
            && OFloatToRawIntBits `elem` pCode plan
          _ -> False
        Left _ -> False)
  ,("wrong primitive and result remain outside typed route",
      case readAstDoc (fixtureDoc "clz16#" "word64") of
        Right ast -> outside (classifyWorkerDoc wanted method docHash sourceHash ast (fixtureDoc "clz16#" "word64"))
        Left _ -> False)
  ,("malformed source cannot be promoted by typed route",
      case readAstDoc (fixtureDoc "clz32#" "word64") of
        Right ast -> outside (classifyWorkerDoc wanted method docHash sourceHash ast (fixtureDoc "clz32#" "word64"))
        Left _ -> False)
  ]

main :: IO ()
main = do
  let failed = [name | (name,ok) <- checks, not ok]
  if null failed
    then putStrLn ("Word32 route boundary checks passed: " ++ show (length checks))
    else mapM_ putStrLn failed >> exitFailure
