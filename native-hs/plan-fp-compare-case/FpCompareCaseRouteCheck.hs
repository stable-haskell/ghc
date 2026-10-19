-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed route boundary for the parent-owned PlanRoute integration.
-- The positive expects the intended v1.6 plan after wiring; it does not
-- freeze an OutsideNativeIR result. No route integration is changed here.
module Main (main) where

import Control.Monad (unless)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import FpCompareCase (projectFpCompareCasePlan)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wantedF, wantedD, wantedEF, wantedED :: WantedWorker
wantedF = WantedWorker "main" "Main" "rawFloatLtCase" "v"
wantedD = WantedWorker "main" "Main" "rawDoubleLtCase" "v"
wantedEF = WantedWorker "main" "Main" "rawFloatEqCase" "v"
wantedED = WantedWorker "main" "Main" "rawDoubleEqCase" "v"
methodF, methodD, methodEF, methodED :: MethodSpec
methodF = MethodSpec "hs/main/Main" "b71" 0 1
methodD = MethodSpec "hs/main/Main" "b72" 0 1
methodEF = MethodSpec "hs/main/Main" "b73" 0 1
methodED = MethodSpec "hs/main/Main" "b74" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

identity :: String -> String -> String -> Maybe String -> Maybe String -> JVal
identity name ns entity unit modul = JObj
  ([ ("entity",JStr entity), ("name",JStr name), ("ns",JStr ns) ]
   ++ maybe [] (\v -> [("unit",JStr v)]) unit
   ++ maybe [] (\v -> [("module",JStr v)]) modul
   ++ if entity == "binding" && ns == "v" && unit == Nothing
        then [("ord",JNum (if name == "x" then "0" else if name == "y" then "1" else "2"))]
        else [])

localX, localY, localCase, topFloat, topDouble, topFloatEq, topDoubleEq :: JVal
localX = identity "x" "v" "binding" Nothing Nothing
localY = identity "y" "v" "binding" Nothing Nothing
localCase = identity "scrut" "v" "binding" Nothing Nothing
topFloat = identity "rawFloatLtCase" "v" "binding" (Just "main") (Just "Main")
topDouble = identity "rawDoubleLtCase" "v" "binding" (Just "main") (Just "Main")
topFloatEq = identity "rawFloatEqCase" "v" "binding" (Just "main") (Just "Main")
topDoubleEq = identity "rawDoubleEqCase" "v" "binding" (Just "main") (Just "Main")

arg :: String -> JVal -> JVal
arg rep ident = JObj [("id",ident),("reps",JArr [JStr rep])]

number :: String -> JVal
number text = JObj [("l",JStr "number"),("type",JStr "int"),("value",JStr text)]

alt :: JVal -> JVal -> JVal
alt con rhs = JObj [("con",con),("binders",JArr []),("rhs",rhs)]
defaultCon, trueCon :: JVal
defaultCon = JObj [("c",JStr "default")]
trueCon = JObj [("c",JStr "lit"),("lit",number "1")]

caseBody :: String -> JVal
caseBody op = JObj
  [("e",JStr "case")
  ,("scrut",JObj [("e",JStr "op"),("op",JObj [("k",JStr "primop"),("name",JStr op)])
      ,("args",JArr [JObj [("var",localX)],JObj [("var",localY)]])
      ,("result_reps",JArr [JStr "int"])])
  ,("binder",JObj [("id",localCase),("reps",JArr [JStr "int"])])
  ,("alt_type",JObj [("t",JStr "prim"),("rep",JStr "int")])
  ,("alts",JArr [alt defaultCon (JObj [("e",JStr "lit"),("lit",number "29")])
      ,alt trueCon (JObj [("e",JStr "lit"),("lit",number "17")])])]

fixture :: String -> String -> String -> JVal
fixture worker rep op = JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft")
  ,("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr [])
  ,("producer",JNull),("profile",JNull),("requires",JArr [])
  ,("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False)
    ,("binds",JArr [JObj
      [("binder",JObj [("id",case worker of
            "rawFloatLtCase" -> topFloat
            "rawDoubleLtCase" -> topDouble
            "rawFloatEqCase" -> topFloatEq
            _ -> topDoubleEq)
        ,("reps",JArr [JStr "lifted"]),("exported",JBool True)])
      ,("rhs",JObj [("kind",JStr "closure"),("update",JStr "reentrant")
        ,("ccs",JStr "dont-care"),("free",JArr [])
        ,("args",JArr [arg rep localX,arg rep localY])
        ,("type_reps",JArr [JStr "int"]),("body",caseBody op)])]])]])]

outside :: LaneVerdict -> Bool
outside OutsideNativeIR = True
outside _ = False

routed :: WantedWorker -> MethodSpec -> JVal -> Bool
routed wanted method source = case readAstDoc source of
  Left _ -> False
  Right ast -> case classifyWorkerDoc wanted method docHash sourceHash ast source of
    UniqueAdmitted plan -> validatePlan plan == Right ()
      && projectFpCompareCasePlan wanted method docHash sourceHash ast == Right plan
      && pWorker plan == WorkerIdent "main" "Main" (wwName wanted) "v"
      && pMethod plan == MethodRef (msOwner method) (msName method)
      && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV16
      && length (pCode plan) == (if floatWorker (wwName wanted) then 33 else 31)
      && branchOp (wwName wanted) `elem` pCode plan
      && (if floatWorker (wwName wanted) then OFCmpG `elem` pCode plan else ODCmpG `elem` pCode plan)
    _ -> False
  where
    floatWorker name = name == "rawFloatLtCase" || name == "rawFloatEqCase"
    branchOp name = if name == "rawFloatEqCase" || name == "rawDoubleEqCase"
      then OIfeq "case_true" else OIflt "case_true"

checks :: [(String,Bool)]
checks =
  [ ("Float compare-case typed route admits exact Float# source", routed wantedF methodF (fixture "rawFloatLtCase" "float" "ltFloat#"))
  , ("Double compare-case typed route admits exact Double# source", routed wantedD methodD (fixture "rawDoubleLtCase" "double" "<##"))
  , ("Float equality-case typed route admits exact Float# source", routed wantedEF methodEF (fixture "rawFloatEqCase" "float" "eqFloat#"))
  , ("Double equality-case typed route admits exact Double# source", routed wantedED methodED (fixture "rawDoubleEqCase" "double" "==##"))
  , ("raw classifier does not admit a new ad hoc case", outside
      (classifyWorker wantedF methodF docHash sourceHash (fixture "rawFloatLtCase" "float" "ltFloat#")))
  , ("unsupported operator remains outside", case readAstDoc (fixture "rawFloatLtCase" "float" "unsupportedFloatCompare#") of
      Right ast -> outside (classifyWorkerDoc wantedF methodF docHash sourceHash ast (fixture "rawFloatLtCase" "float" "unsupportedFloatCompare#"))
      Left _ -> False)
  ]

main :: IO ()
main = do
  let failed = [name | (name,ok) <- checks, not ok]
  unless (null failed) (mapM_ (hPutStrLn stderr) failed >> exitFailure)
  putStrLn ("FP compare-case typed route checks passed: " ++ show (length checks))
