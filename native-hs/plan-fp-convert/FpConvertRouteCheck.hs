-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Paired SAME-JVal/typed-AST classifier controls, not full validation/capture.
-- Requires the integrator's additive FloatConvert/DoubleConvert import/outcome
-- in the actual PlanRoute. No substitute classifier or production shared edit
-- lives in this fixture. All Haskell/native/JAR execution remains UNRUN until
-- the assembled build.
-- Declared table: 7 binding/layout + 7 shape refusal + 2 legacy = 16.
module Main (main) where

import FpConvert (projectFpConvertPlan)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted=WantedWorker "main" "Main" "rawConvert" "v"
method :: MethodSpec
method=MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash=replicate 64 'a'
sourceHash=replicate 64 'b'
local :: String -> Integer -> JVal
local name ordinal=JObj [("entity",JStr "binding"),("name",JStr name),("ns",JStr "v"),("ord",JNum (show ordinal))]
x :: JVal
x=local "x" 0
binder :: JVal -> String -> JVal
binder i rep=JObj [("id",i),("reps",JArr [JStr rep])]
var :: JVal -> JVal
var i=JObj [("var",i)]
operation :: String -> String -> [JVal] -> JVal
operation name rep args=JObj [("e",JStr "op"),("op",JObj [("k",JStr "primop"),("name",JStr name)])
  ,("args",JArr args),("result_reps",JArr [JStr rep])]
closure :: String -> String -> String -> String -> [JVal] -> [JVal] -> JVal -> JVal
closure update ccs formalRep resultRep free args expression=JObj [("kind",JStr "closure"),("update",JStr update),("ccs",JStr ccs)
  ,("free",JArr free),("args",JArr args),("type_reps",JArr [JStr resultRep]),("body",expression)]
widenBody, narrowBody :: JVal
widenBody=operation "float2Double#" "double" [var x]
narrowBody=operation "double2Float#" "float" [var x]
outRep :: String -> String
outRep "float"="double"
outRep "double"="float"
outRep rep=rep
validRhs :: String -> JVal -> JVal
validRhs rep body=closure "reentrant" "dont-care" rep (outRep rep) [] [binder x rep] body
document :: JVal -> JVal
document rhs=JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft"),("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr []),("producer",JNull),("profile",JNull)
  ,("requires",JArr []),("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False),("binds",JArr
    [JObj [("binder",JObj [("id",JObj [("entity",JStr "binding"),("unit",JStr "main"),("module",JStr "Main")
        ,("name",JStr "rawConvert"),("ns",JStr "v")]),("reps",JArr [JStr "lifted"]),("exported",JBool True)])
      ,("rhs",rhs)]])]])]
legacyBinary :: String -> JVal
legacyBinary name=JObj [("e",JStr "op"),("op",JObj [("k",JStr "primop"),("name",JStr name)])
  ,("args",JArr [var x, var x]),("result_reps",JArr [JStr "int"])]
route :: MethodSpec -> JVal -> Either String LaneVerdict
route target raw=do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc wanted target docHash sourceHash ast raw)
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

laneChecks :: (String, String, JVal, Int) -> [(String, Bool)]
laneChecks (lane, rep, body, ops) =
  let raw = document (validRhs rep body)
  in [(lane ++ " same reader document uniquely selects exact producer",case readAstDoc raw of
      Right ast -> unique (\p -> projectFpConvertPlan wanted method docHash sourceHash ast==Right p) (route method raw)
      Left _ -> False)
  ,(lane ++ " v1.9 fixed shape/bindings",unique (\p -> aGate (pAdmission p)==planGateV19 && length (pCode p)==ops
      && pSlots p==[SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pMethod p==MethodRef "hs/main/Main" "b7"
      && pDocHash p==docHash && pSrcHash p==sourceHash && [ids | OLabel _ ids <- pCode p]==[[0,1]]
      && (parseJson (encodePlan p) >>= decodePlan)==Right p) (route method raw))]

checks :: [(String,Bool)]
checks = concatMap laneChecks
  [("widen", "float", widenBody, 19), ("narrow", "double", narrowBody, 21)]
  ++ [("legacy raw remains outside",case classifyWorker wanted method docHash sourceHash raw of OutsideNativeIR -> True; _ -> False)
    | let raw = document (validRhs "float" widenBody)]
  ++ [("bankX",outside (route (method {msBankX=1}) raw)),("bankY",outside (route (method {msBankY=0}) raw))
    | let raw = document (validRhs "float" widenBody)]
  ++ [("shape refusal "++name,outside (route method (document rhs)))
    | (name, rhs) <-
      [("top update",closure "jumped-to" "dont-care" "float" "double" [] [binder x "float"] widenBody)
      ,("ccs caf",closure "reentrant" "caf" "float" "double" [] [binder x "float"] widenBody)
      ,("capture",closure "reentrant" "dont-care" "float" "double" [x] [binder x "float"] widenBody)
      ,("extra formal",closure "reentrant" "dont-care" "float" "double" [] [binder x "float", binder x "float"] widenBody)
      ,("wrong primop",closure "reentrant" "dont-care" "float" "double" [] [binder x "float"] (operation "+#" "float" [var x]))
      ,("swapped lane op",closure "reentrant" "dont-care" "float" "double" [] [binder x "float"] narrowBody)
      ,("result input rep",closure "reentrant" "dont-care" "float" "float" [] [binder x "float"] widenBody)]]
  ++ [("unchanged legacy "++name,case readAstDoc old of
      Right ast -> let previous=classifyWorker wanted method docHash sourceHash old
                  in unique (const True) (Right previous) && same previous (classifyWorkerDoc wanted method docHash sourceHash ast old)
      Left _ -> False) | name <- ["+#","-#"],let old=document (validRhs "int" (legacyBinary name))]

main :: IO ()
main=do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ")++name)) checks
  if and (map snd checks)
    then putStrLn ("FP convert route: "++show (length checks)++" controls passed")
    else exitFailure
