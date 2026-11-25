-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused typed-route positive and refusal boundaries for clz#.
-- Actual source capture and compiler execution remain UNRUN.
module Main (main) where

import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import WordClz (projectWordClzPlan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawClz" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

global, local :: JVal
global = JObj
  [("entity",JStr "binding"),("unit",JStr "main"),("module",JStr "Main")
  ,("name",JStr "rawClz"),("ns",JStr "v")]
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
          ,("result_reps",JArr [JStr resultRep])])]])]])])]

exact :: JVal
exact = fixtureDoc "clz#" "word" "word"

outside :: LaneVerdict -> Bool
outside OutsideNativeIR = True
outside _ = False

-- | Typed verdict for one raw fixture; a decode failure reports as
-- ambiguous so a malformed fixture fails loudly instead of passing
-- vacuously through the refusal branch.
verdict :: WantedWorker -> MethodSpec -> String -> String -> JVal -> LaneVerdict
verdict want target docH srcH raw = case readAstDoc raw of
  Right ast -> classifyWorkerDoc want target docH srcH ast raw
  Left _ -> AmbiguousLanes

-- | This family's own refusal; a decode failure reports admitted so a
-- malformed fixture fails loudly instead of passing vacuously.
refused :: JVal -> Bool
refused raw = case readAstDoc raw of
  Right ast -> case projectWordClzPlan wanted method docHash sourceHash ast of
    Left _ -> True
    Right _ -> False
  Left _ -> False

-- | Sibling lanes still admit their own primops exactly once: the new
-- lane neither steals their documents nor forces ambiguity.
admitted :: JVal -> Bool
admitted raw = case verdict wanted method docHash sourceHash raw of
  UniqueAdmitted _ -> True
  _ -> False

checks :: [(String, Bool)]
checks =
  [("legacy classifier leaves clz# OutsideNativeIR",
      outside (classifyWorker wanted method docHash sourceHash exact))
  ,("typed route admits the validated v1.4 54-op clz plan",
      case readAstDoc exact of
        Right ast -> case classifyWorkerDoc wanted method docHash sourceHash ast exact of
          UniqueAdmitted plan -> validatePlan plan == Right ()
            && projectWordClzPlan wanted method docHash sourceHash ast == Right plan
            && pWorker plan == WorkerIdent "main" "Main" "rawClz" "v"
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
  ,("wrong-sized primops refuse this family",
      all refused
        [fixtureDoc "clz8#" "word" "word"
        ,fixtureDoc "clz16#" "word" "word"
        ,fixtureDoc "clz32#" "word" "word"
        ,fixtureDoc "clz64#" "word64" "word"])
  ,("sibling lanes still admit their own primops exactly once",
      all admitted
        [fixtureDoc "clz8#" "word" "word"
        ,fixtureDoc "clz16#" "word" "word"
        ,fixtureDoc "clz32#" "word" "word"
        ,fixtureDoc "clz64#" "word64" "word"])
  ,("wrong representations refuse",
      all outside
        [verdict wanted method docHash sourceHash (fixtureDoc "clz#" "word64" "word")
        ,verdict wanted method docHash sourceHash (fixtureDoc "clz#" "word" "word64")])
  ,("stale doc/source hash refuses",
      all outside
        [verdict wanted method "short" sourceHash exact
        ,verdict wanted method docHash "short" exact])
  ,("same short name under a different unit/module refuses",
      all outside
        [verdict wanted {wwUnit = "other"} method docHash sourceHash exact
        ,verdict wanted {wwModule = "Other"} method docHash sourceHash exact])
  ]

main :: IO ()
main = do
  let failed = [name | (name, ok) <- checks, not ok]
  if null failed
    then putStrLn ("Word leading-zero route checks passed: " ++ show (length checks))
    else mapM_ putStrLn failed >> exitFailure
