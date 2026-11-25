-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Paired SAME-JVal/typed-AST route controls for the three direct
-- sized-Int negate lanes (negateInt8#/negateInt16#/negateInt32# over
-- int8/int16/int32 reps), mirroring the convert route template.
-- Route status: projectSizedIntNegatePlan is registered as a legacy
-- lane outcome. classifyWorkerDoc adds no typed sized-negate projector,
-- so its positives defer to the same legacy classification; they do not
-- double-admit. All Haskell/native/JAR execution remains UNRUN until the
-- assembled build.
-- Declared table: 6 per-lane positives + 9 per-lane wrong-op/rep
-- mutants + 5 shape refusals + 2 bank guards + 2 stale-hash guards
-- + 2 unit/module guards + 1 raw-outside + 2 legacy agreement = 29.
module Main (main) where

import SizedIntNegate (projectSizedIntNegatePlan)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

method :: MethodSpec
method=MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash, staleHash :: String
docHash=replicate 64 'a'
sourceHash=replicate 64 'b'
staleHash=replicate 64 'c'
lanes :: [(String, String, String, Integer)]
lanes=[("rawNegateInt8","int8","negateInt8#",56)
  ,("rawNegateInt16","int16","negateInt16#",48)
  ,("rawNegateInt32","int32","negateInt32#",32)]
wantedFor :: String -> WantedWorker
wantedFor worker=WantedWorker "main" "Main" worker "v"
local :: String -> Integer -> JVal
local name ordinal=JObj [("entity",JStr "binding"),("name",JStr name),("ns",JStr "v"),("ord",JNum (show ordinal))]
x :: JVal
x=local "x" 0
y :: JVal
y=local "y" 1
binder :: JVal -> String -> JVal
binder i rep=JObj [("id",i),("reps",JArr [JStr rep])]
var :: JVal -> JVal
var i=JObj [("var",i)]
operation :: String -> String -> [JVal] -> JVal
operation name rep args=JObj [("e",JStr "op"),("op",JObj [("k",JStr "primop"),("name",JStr name)])
  ,("args",JArr args),("result_reps",JArr [JStr rep])]
closure :: String -> String -> String -> [JVal] -> [JVal] -> JVal -> JVal
closure update ccs resultRep free args expression=JObj [("kind",JStr "closure"),("update",JStr update),("ccs",JStr ccs)
  ,("free",JArr free),("args",JArr args),("type_reps",JArr [JStr resultRep]),("body",expression)]
validRhs :: String -> JVal -> JVal
validRhs rep body=closure "reentrant" "dont-care" rep [] [binder x rep] body
validBinaryRhs :: String -> JVal -> JVal
validBinaryRhs rep body=closure "reentrant" "dont-care" rep []
  [binder x rep,binder y rep] body
document :: String -> JVal -> JVal
document worker rhs=JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft"),("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr []),("producer",JNull),("profile",JNull)
  ,("requires",JArr []),("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False),("binds",JArr
    [JObj [("binder",JObj [("id",JObj [("entity",JStr "binding"),("unit",JStr "main"),("module",JStr "Main")
        ,("name",JStr worker),("ns",JStr "v")]),("reps",JArr [JStr "lifted"]),("exported",JBool True)])
      ,("rhs",rhs)]])]])]
legacyBinary :: String -> JVal
legacyBinary name=operation name "int" [var x,var y]
otherOp :: String -> String
otherOp "int8"="negateInt16#"
otherOp "int16"="negateInt32#"
otherOp _="negateInt8#"
route :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String LaneVerdict
route want target doc source raw=do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc want target doc source ast raw)
unique :: (Plan -> Bool) -> Either String LaneVerdict -> Bool
unique test (Right (UniqueAdmitted p))=validatePlan p==Right () && test p
unique _ _=False
outside :: Either String LaneVerdict -> Bool
outside (Right OutsideNativeIR)=True
outside _=False
same :: LaneVerdict -> LaneVerdict -> Bool
same OutsideNativeIR OutsideNativeIR=True
same (UniqueAdmitted p) (UniqueAdmitted q)=p==q
same AmbiguousLanes AmbiguousLanes=True
same LaneLowerRefused LaneLowerRefused=True
same _ _=False
pinnedPlan :: String -> Integer -> Plan -> Bool
pinnedPlan worker shift p=pWorker p==WorkerIdent "main" "Main" worker "v"
  && pMethod p==MethodRef "hs/main/Main" "b7"
  && pDocHash p==docHash && pSrcHash p==sourceHash
  && aGate (pAdmission p)==planGateV12 && length (pCode p)==21
  && pSlots p==[SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved p==exactReserved
  && [ids | OLabel _ ids <- pCode p]==[[0,1]]
  && [n | OLdcInt n <- pCode p]==[0,shift,shift,0,2]
  && (parseJson (encodePlan p) >>= decodePlan)==Right p
laneChecks :: (String, String, String, Integer) -> [(String, Bool)]
laneChecks (worker, rep, op, shift) =
  let want=wantedFor worker
      raw=document worker (validRhs rep (operation op rep [var x]))
  in [(rep ++ " same reader document uniquely selects exact projector",case readAstDoc raw of
      Right _ -> unique (\p -> projectSizedIntNegatePlan want method docHash sourceHash raw==Right p) (route want method docHash sourceHash raw)
      Left _ -> False)
  ,(rep ++ " v1.2 fixed shape/bindings",unique (pinnedPlan worker shift) (route want method docHash sourceHash raw))
  ,(rep ++ " swapped-lane op refuses",outside (route want method docHash sourceHash
    (document worker (validRhs rep (operation (otherOp rep) rep [var x])))))
  ,(rep ++ " legacy negateInt# refuses",outside (route want method docHash sourceHash
    (document worker (validRhs rep (operation "negateInt#" rep [var x])))))
  ,(rep ++ " int formal rep refuses",outside (route want method docHash sourceHash
    (document worker (closure "reentrant" "dont-care" rep [] [binder x "int"] (operation op rep [var x])))))]

checks :: [(String,Bool)]
checks = concatMap laneChecks lanes
  ++ [("legacy raw remains outside",case classifyWorker want8 method docHash sourceHash raw8 of OutsideNativeIR -> True; _ -> False)]
  ++ [("bankX " ++ show n ++ " refuses",outside (route want8 (method {msBankX=n}) docHash sourceHash raw8)) | n <- [1,5]]
  ++ [("stale doc hash misses pinned positive",not (unique (pinnedPlan worker8 56) (route want8 method staleHash sourceHash raw8)))
     ,("stale source hash misses pinned positive",not (unique (pinnedPlan worker8 56) (route want8 method docHash staleHash raw8)))]
  ++ [("wrong unit refuses",outside (route (WantedWorker "other" "Main" worker8 "v") method docHash sourceHash raw8))
     ,("wrong module refuses",outside (route (WantedWorker "main" "Other" worker8 "v") method docHash sourceHash raw8))]
  ++ [("shape refusal "++name,outside (route want8 method docHash sourceHash (document worker8 rhs)))
    | (name, rhs) <-
      [("top update",closure "jumped-to" "dont-care" "int8" [] [binder x "int8"] body8)
      ,("capture",closure "reentrant" "dont-care" "int8" [x] [binder x "int8"] body8)
      ,("extra formal",closure "reentrant" "dont-care" "int8" [] [binder x "int8", binder x "int8"] body8)
      ,("wrong primop",closure "reentrant" "dont-care" "int8" [] [binder x "int8"] (operation "+#" "int8" [var x]))
      ,("result input rep",closure "reentrant" "dont-care" "int8" [] [binder x "int8"] (operation "negateInt8#" "int" [var x]))]]
  ++ [("unchanged legacy +# remains admitted by both paths",case readAstDoc legacyAdd of
      Right ast -> let previous=classifyWorker want8 method docHash sourceHash legacyAdd
                  in unique (const True) (Right previous)
                    && same previous (classifyWorkerDoc want8 method docHash sourceHash ast legacyAdd)
      Left _ -> False)]
  ++ [("unchanged unary negateInt# remains admitted by both paths",case readAstDoc legacyNegate of
      Right ast -> let previous=classifyWorker want8 method docHash sourceHash legacyNegate
                  in unique (const True) (Right previous)
                    && same previous (classifyWorkerDoc want8 method docHash sourceHash ast legacyNegate)
      Left _ -> False)]
  where
    worker8="rawNegateInt8"
    want8=wantedFor worker8
    raw8=document worker8 (validRhs "int8" (operation "negateInt8#" "int8" [var x]))
    body8=operation "negateInt8#" "int8" [var x]
    legacyAdd=document worker8 (validBinaryRhs "int" (legacyBinary "+#"))
    legacyNegate=document worker8 (validRhs "int" (operation "negateInt#" "int" [var x]))

main :: IO ()
main=do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ")++name)) checks
  if and (map snd checks)
    then putStrLn ("SizedInt negate route: "++show (length checks)++" controls passed")
    else exitFailure
