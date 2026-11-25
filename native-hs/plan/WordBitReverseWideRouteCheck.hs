-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused typed-route positive and refusal boundaries for the wide
-- bitReverse32#/64# family (frozen native-plan-v1.12 fixed lreverse).
-- Actual source capture and compiler execution remain UNRUN.
module Main (main) where

import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import WordBitReverseWide (projectWordBitReverseWidePlan)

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
          ,("result_reps",JArr [JStr resultRep])])]])]])])]

exact32, exact64 :: JVal
exact32 = fixtureDoc "bitReverse32#" "rawBitReverse32" "word" "word" "word"
exact64 = fixtureDoc "bitReverse64#" "rawBitReverse64" "word64" "word64" "word64"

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

-- | This family's own refusal; a decode failure reports admitted so a
-- malformed fixture fails loudly instead of passing vacuously.
refused :: String -> JVal -> Bool
refused worker raw = case readAstDoc raw of
  Right ast -> case projectWordBitReverseWidePlan (wantedFor worker) method docHash sourceHash ast of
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
  [("legacy classifier leaves wide bit-reverse OutsideNativeIR",
      all outside
        [classifyWorker (wantedFor "rawBitReverse32") method docHash sourceHash exact32
        ,classifyWorker (wantedFor "rawBitReverse64") method docHash sourceHash exact64])
  ,("typed route admits the validated v1.12 18-op bitReverse32# plan",
      case readAstDoc exact32 of
        Right ast -> case classifyWorkerDoc (wantedFor "rawBitReverse32") method docHash sourceHash ast exact32 of
          UniqueAdmitted plan -> validatePlan plan == Right ()
            && projectWordBitReverseWidePlan (wantedFor "rawBitReverse32") method docHash sourceHash ast == Right plan
            && pWorker plan == WorkerIdent "main" "Main" "rawBitReverse32" "v"
            && pMethod plan == MethodRef "hs/main/Main" "b7"
            && aGate (pAdmission plan) == planGateV112
            && pReserved plan == exactReserved
            && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
            && length (pCode plan) == 18
            && OLReverse `elem` pCode plan
            && OLUShr `elem` pCode plan
          _ -> False
        Left _ -> False)
  ,("typed route admits the validated v1.12 16-op bitReverse64# plan",
      case readAstDoc exact64 of
        Right ast -> case classifyWorkerDoc (wantedFor "rawBitReverse64") method docHash sourceHash ast exact64 of
          UniqueAdmitted plan -> validatePlan plan == Right ()
            && projectWordBitReverseWidePlan (wantedFor "rawBitReverse64") method docHash sourceHash ast == Right plan
            && pWorker plan == WorkerIdent "main" "Main" "rawBitReverse64" "v"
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
        && refused "sibClz" (fixtureDoc "clz#" "sibClz" "word" "word" "word")
        && refused "sibClz64" (fixtureDoc "clz64#" "sibClz64" "word64" "word64" "word64"))
  ,("sibling lanes still admit their own primops exactly once",
      admitted "sibClz" (fixtureDoc "clz#" "sibClz" "word" "word" "word")
        && admitted "sibClz64" (fixtureDoc "clz64#" "sibClz64" "word64" "word64" "word64"))
  ,("wrong representations refuse",
      all outside
        [verdict "rawBitReverse32" (fixtureDoc "bitReverse32#" "rawBitReverse32" "word64" "word" "word")
        ,verdict "rawBitReverse64" (fixtureDoc "bitReverse64#" "rawBitReverse64" "word" "word64" "word64")
        ,verdict "rawBitReverse64" (fixtureDoc "bitReverse64#" "rawBitReverse64" "word64" "word" "word")
        ,verdict "rawBitReverse64" (fixtureDoc "bitReverse64#" "rawBitReverse64" "word64" "word64" "word")])
  ,("stale doc/source hash refuses",
      all outside
        [classifyWorker (wantedFor "rawBitReverse32") method "short" sourceHash exact32
        ,classifyWorker (wantedFor "rawBitReverse32") method docHash "short" exact32])
  ,("same short name under a different unit/module refuses",
      all outside
        [verdictAs (wantedFor "rawBitReverse32") {wwUnit = "other"} exact32
        ,verdictAs (wantedFor "rawBitReverse32") {wwModule = "Other"} exact32])
  ]

main :: IO ()
main = do
  let failed = [name | (name, ok) <- checks, not ok]
  if null failed
    then putStrLn ("Word wide bit-reverse route checks passed: " ++ show (length checks))
    else mapM_ putStrLn failed >> exitFailure
