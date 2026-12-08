-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused typed-route positive and refusal boundaries for the generic
-- bitReverse# family (frozen native-plan-v1.12 fixed lreverse, full word).
-- Actual source capture and compiler execution remain UNRUN.
module Main (main) where

import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import WordBitReverseNative (projectWordBitReverseNativePlan)

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

wantedFor :: String -> WantedWorker
wantedFor name = WantedWorker "main" "Main" name "v"

globalFor, localFor :: String -> JVal
globalFor worker = JObj
  [("entity",JStr "binding"),("unit",JStr "main"),("module",JStr "Main")
  ,("name",JStr worker),("ns",JStr "v")]
localFor _ = JObj
  [("entity",JStr "binding"),("name",JStr "x"),("ns",JStr "v"),("ord",JNum "0")]

fixtureDoc :: String -> String -> String -> String -> String -> JVal
fixtureDoc operation worker formalRep closureRep resultRep = JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft")
  ,("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr [])
  ,("producer",JNull),("profile",JNull),("requires",JArr [])
  ,("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False)
    ,("binds",JArr [JObj
      [("binder",JObj [("id",globalFor worker),("reps",JArr [JStr "lifted"]),("exported",JBool True)])
      ,("rhs",JObj [("kind",JStr "closure"),("update",JStr "reentrant")
        ,("ccs",JStr "dont-care"),("free",JArr [])
        ,("args",JArr [JObj [("id",localFor worker),("reps",JArr [JStr formalRep])]])
        ,("type_reps",JArr [JStr closureRep])
        ,("body",JObj [("e",JStr "op")
          ,("op",JObj [("k",JStr "primop"),("name",JStr operation)])
          ,("args",JArr [JObj [("var",localFor worker)]])
          ,("result_reps",JArr [JStr resultRep])])])]])]])]

exact :: JVal
exact = fixtureDoc "bitReverse#" "rawBitReverse" "word" "word" "word"

outside :: LaneVerdict -> Bool
outside OutsideNativeIR = True
outside _ = False

-- | Typed verdict for one raw fixture; a decode failure reports as
-- ambiguous so a malformed fixture fails loudly instead of passing
-- vacuously through the refusal branch.
verdict :: String -> JVal -> LaneVerdict
verdict worker = verdictAs (wantedFor worker)

verdictAs :: WantedWorker -> JVal -> LaneVerdict
verdictAs want raw = case readAstDoc raw of
  Right ast -> classifyWorkerDoc want method docHash sourceHash ast raw
  Left _ -> AmbiguousLanes

routeAs :: MethodSpec -> JVal -> LaneVerdict
routeAs target raw = case readAstDoc raw of
  Right ast -> classifyWorkerDoc (wantedFor "rawBitReverse") target docHash sourceHash ast raw
  Left _ -> AmbiguousLanes

-- | This family's own refusal; a decode failure reports admitted so a
-- malformed fixture fails loudly instead of passing vacuously.
refused :: String -> JVal -> Bool
refused worker raw = case readAstDoc raw of
  Right ast -> case projectWordBitReverseNativePlan (wantedFor worker) method docHash sourceHash ast of
    Left _ -> True
    Right _ -> False
  Left _ -> False

-- | Sibling lanes still admit their own primops exactly once: the new
-- lane neither steals their documents nor forces ambiguity.
admitted :: String -> JVal -> Bool
admitted worker raw = case verdict worker raw of
  UniqueAdmitted _ -> True
  _ -> False

checks :: [(String, Bool)]
checks =
  [("legacy classifier leaves generic bit-reverse OutsideNativeIR",
      outside (classifyWorker (wantedFor "rawBitReverse") method docHash sourceHash exact))
  ,("typed route admits the validated v1.12 16-op generic plan",
      case readAstDoc exact of
        Right ast -> case classifyWorkerDoc (wantedFor "rawBitReverse") method docHash sourceHash ast exact of
          UniqueAdmitted plan -> validatePlan plan == Right ()
            && projectWordBitReverseNativePlan (wantedFor "rawBitReverse") method docHash sourceHash ast == Right plan
            && pWorker plan == WorkerIdent "main" "Main" "rawBitReverse" "v"
            && pMethod plan == MethodRef "hs/main/Main" "b7"
            && aGate (pAdmission plan) == planGateV112
            && pReserved plan == exactReserved
            && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
            && length (pCode plan) == 16
            && OLReverse `elem` pCode plan
            && OLUShr `notElem` pCode plan
          _ -> False
        Left _ -> False)
  ,("wrong-sized primops refuse this family",
      refused "sib8" (fixtureDoc "bitReverse8#" "sib8" "word" "word" "word")
        && refused "sib16" (fixtureDoc "bitReverse16#" "sib16" "word" "word" "word")
        && refused "sib32" (fixtureDoc "bitReverse32#" "sib32" "word" "word" "word")
        && refused "sib64" (fixtureDoc "bitReverse64#" "sib64" "word64" "word64" "word64"))
  ,("sibling lanes still admit their own primops exactly once",
      admitted "sib32" (fixtureDoc "bitReverse32#" "sib32" "word" "word" "word")
        && admitted "sib64" (fixtureDoc "bitReverse64#" "sib64" "word64" "word64" "word64"))
  ,("wrong representations refuse",
      all outside
        [verdict "rawBitReverse" (fixtureDoc "bitReverse#" "rawBitReverse" "word64" "word" "word")
        ,verdict "rawBitReverse" (fixtureDoc "bitReverse#" "rawBitReverse" "word" "word64" "word")
        ,verdict "rawBitReverse" (fixtureDoc "bitReverse#" "rawBitReverse" "word" "word" "word64")])
  ,("wrong namespace refuses",
      all outside
        [verdictAs (wantedFor "rawBitReverse") {wwNs = "f"} exact])
  ,("wrong bank refuses",
      outside (routeAs (method {msBankX = 5}) exact))
  ,("stale doc/source hash refuses",
      all outside
        [classifyWorker (wantedFor "rawBitReverse") method "short" sourceHash exact
        ,classifyWorker (wantedFor "rawBitReverse") method docHash "short" exact])
  ,("same short name under a different unit/module refuses",
      all outside
        [verdictAs (wantedFor "rawBitReverse") {wwUnit = "other"} exact
        ,verdictAs (wantedFor "rawBitReverse") {wwModule = "Other"} exact])
  ]

main :: IO ()
main = do
  let failed = [name | (name, ok) <- checks, not ok]
  if null failed
    then putStrLn ("Word generic bit-reverse route checks passed: " ++ show (length checks))
    else mapM_ putStrLn failed >> exitFailure
