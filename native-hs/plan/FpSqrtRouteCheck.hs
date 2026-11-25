-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Paired SAME-JVal lane-wrapper controls, not full validation/capture.
-- The sqrt lanes are registered in the shared PlanRoute; these
-- controls exercise projectFloatSqrtPlan/projectDoubleSqrtPlan directly
-- plus the shared typed classifier and the legacy classifier, so no
-- production shared edit lives here.
-- All Haskell/native/JAR execution remains UNRUN until the assembled build.
-- Declared table: 6 lane + 4 shared route + 1 legacy raw + 2 bank + 7 shape refusal + 2 legacy = 22.
module Main (main) where

import Data.Either (isLeft)
import FpSqrt (projectFpSqrtPlan, projectFloatSqrtPlan, projectDoubleSqrtPlan)
import Jstg.Ast (AstDoc, readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted=WantedWorker "main" "Main" "rawSqrt" "v"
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
closure :: String -> String -> String -> [JVal] -> [JVal] -> JVal -> JVal
closure update ccs resultRep free args expression=JObj [("kind",JStr "closure"),("update",JStr update),("ccs",JStr ccs)
  ,("free",JArr free),("args",JArr args),("type_reps",JArr [JStr resultRep]),("body",expression)]
floatBody, doubleBody :: JVal
floatBody=operation "sqrtFloat#" "float" [var x]
doubleBody=operation "sqrtDouble#" "double" [var x]
validRhs :: String -> JVal -> JVal
validRhs rep body=closure "reentrant" "dont-care" rep [] [binder x rep] body
document :: JVal -> JVal
document rhs=JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft"),("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr []),("producer",JNull),("profile",JNull)
  ,("requires",JArr []),("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False),("binds",JArr
    [JObj [("binder",JObj [("id",JObj [("entity",JStr "binding"),("unit",JStr "main"),("module",JStr "Main")
        ,("name",JStr "rawSqrt"),("ns",JStr "v")]),("reps",JArr [JStr "lifted"]),("exported",JBool True)])
      ,("rhs",rhs)]])]])]
legacyBinary :: String -> JVal
legacyBinary name=JObj [("e",JStr "op"),("op",JObj [("k",JStr "primop"),("name",JStr name)])
  ,("args",JArr [var x, var x]),("result_reps",JArr [JStr "int"])]
admits :: (Plan -> Bool) -> Either String Plan -> Bool
admits test (Right p)=validatePlan p==Right () && test p
admits _ _=False
enter :: (WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan)
  -> MethodSpec -> AstDoc -> Either String Plan
enter entry target ast=entry wanted target docHash sourceHash ast
route :: MethodSpec -> JVal -> Either String LaneVerdict
route target raw=do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc wanted target docHash sourceHash ast raw)
unique :: (Plan -> Bool) -> Either String LaneVerdict -> Bool
unique test (Right (UniqueAdmitted p))=validatePlan p==Right () && test p
unique _ _=False

laneChecks :: (String, String, JVal, Int) -> [(String, Bool)]
laneChecks (lane, rep, body, ops) =
  let raw = document (validRhs rep body)
      entry = if lane == "float" then projectFloatSqrtPlan else projectDoubleSqrtPlan
      otherEntry = if lane == "float" then projectDoubleSqrtPlan else projectFloatSqrtPlan
  in [(lane ++ " same reader document selects exact producer",case readAstDoc raw of
      Right ast -> admits (\p -> projectFpSqrtPlan wanted method docHash sourceHash ast==Right p) (enter entry method ast)
      Left _ -> False)
  ,(lane ++ " v1.10 fixed shape/bindings",case readAstDoc raw of
      Right ast -> admits (\p -> aGate (pAdmission p)==planGateV110 && length (pCode p)==ops
        && pSlots p==[SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pMethod p==MethodRef "hs/main/Main" "b7"
        && pDocHash p==docHash && pSrcHash p==sourceHash && [ids | OLabel _ ids <- pCode p]==[[0,1]]
        && (parseJson (encodePlan p) >>= decodePlan)==Right p) (enter entry method ast)
      Left _ -> False)
  ,(lane ++ " cross-lane wrapper refuses",case readAstDoc raw of
      Right ast -> isLeft (enter otherEntry method ast)
      Left _ -> False)
  ,(lane ++ " shared route uniquely admits exact producer",case readAstDoc raw of
      Right ast -> unique (\p -> projectFpSqrtPlan wanted method docHash sourceHash ast==Right p) (route method raw)
      Left _ -> False)
  ,(lane ++ " shared route v1.10 fixed shape/bindings",unique (\p -> aGate (pAdmission p)==planGateV110 && length (pCode p)==ops
      && pSlots p==[SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pMethod p==MethodRef "hs/main/Main" "b7"
      && pDocHash p==docHash && pSrcHash p==sourceHash && [ids | OLabel _ ids <- pCode p]==[[0,1]]
      && (parseJson (encodePlan p) >>= decodePlan)==Right p) (route method raw))]

checks :: [(String,Bool)]
checks = concatMap laneChecks
  [("float", "float", floatBody, 24), ("double", "double", doubleBody, 18)]
  ++ [("legacy raw remains outside",case classifyWorker wanted method docHash sourceHash raw of OutsideNativeIR -> True; _ -> False)
    | let raw = document (validRhs "float" floatBody)]
  ++ (let raw = document (validRhs "float" floatBody)
      in [("bankX",isLeft (case readAstDoc raw of
          Right ast -> projectFloatSqrtPlan wanted (method {msBankX=1}) docHash sourceHash ast
          Left err -> Left err))
        ,("bankY",isLeft (case readAstDoc raw of
          Right ast -> projectFloatSqrtPlan wanted (method {msBankY=0}) docHash sourceHash ast
          Left err -> Left err))])
  ++ [("shape refusal "++name,isLeft (case readAstDoc (document rhs) of
      Right ast -> projectFloatSqrtPlan wanted method docHash sourceHash ast
      Left err -> Left err))
    | (name, rhs) <-
      [("top update",closure "jumped-to" "dont-care" "float" [] [binder x "float"] floatBody)
      ,("ccs caf",closure "reentrant" "caf" "float" [] [binder x "float"] floatBody)
      ,("capture",closure "reentrant" "dont-care" "float" [x] [binder x "float"] floatBody)
      ,("extra formal",closure "reentrant" "dont-care" "float" [] [binder x "float", binder x "float"] floatBody)
      ,("wrong primop",closure "reentrant" "dont-care" "float" [] [binder x "float"] (operation "+#" "float" [var x]))
      ,("swapped lane op",closure "reentrant" "dont-care" "float" [] [binder x "float"] doubleBody)
      ,("swapped closure rep",closure "reentrant" "dont-care" "double" [] [binder x "float"] floatBody)]]
  ++ [("unchanged legacy "++name,case readAstDoc old of
      Right _ -> case classifyWorker wanted method docHash sourceHash old of
        OutsideNativeIR -> True
        _ -> False
      Left _ -> False) | name <- ["+#","-#"],let old=document (validRhs "int" (legacyBinary name))]

main :: IO ()
main=do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ")++name)) checks
  if and (map snd checks)
    then putStrLn ("FP sqrt route: "++show (length checks)++" controls passed")
    else exitFailure
