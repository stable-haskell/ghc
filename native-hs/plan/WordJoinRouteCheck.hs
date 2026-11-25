-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Paired SAME-JVal/typed-AST classifier controls, not full validation/capture.
-- Requires Root's additive WordJoin import/outcome in the actual PlanRoute.
-- No substitute classifier or production shared edit lives in this fixture.
-- All Haskell/native/JAR execution remains UNRUN until the assembled build.
-- Declared table: 5 binding/layout + 7 shape refusal + 4 legacy = 16.
module Main (main) where

import WordJoin (projectWordJoinPlan)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted=WantedWorker "main" "Main" "rawJoinWord" "v"
method :: MethodSpec
method=MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash=replicate 64 'a'
sourceHash=replicate 64 'b'
local :: String -> Integer -> JVal
local name ordinal=JObj [("entity",JStr "binding"),("name",JStr name),("ns",JStr "v"),("ord",JNum (show ordinal))]
x,y,join,z,condition,positive,zero :: JVal
x=local "x" 0; y=local "y" 1; join=local "finish" 2; z=local "z" 3
condition=local "condition" 4; positive=local "positive" 5; zero=local "zero" 6
binder :: JVal -> String -> JVal
binder i rep=JObj [("id",i),("reps",JArr [JStr rep])]
var :: JVal -> JVal
var i=JObj [("var",i)]
number :: String -> JVal
number n=JObj [("lit",JObj [("l",JStr "number"),("type",JStr "word"),("value",JStr n)])]
operation :: String -> [JVal] -> JVal
operation name args=JObj [("e",JStr "op"),("op",JObj [("k",JStr "primop"),("name",JStr name)])
  ,("args",JArr args),("result_reps",JArr [JStr (if name=="eqWord#" then "int" else "word")])]
app :: JVal -> [JVal] -> JVal
app f args=JObj [("e",JStr "app"),("fun",f),("args",JArr args)]
defaultCon :: JVal
defaultCon=JObj [("c",JStr "default")]
alternative :: JVal -> JVal -> JVal
alternative con expression=JObj [("con",con),("binders",JArr []),("rhs",expression)]
caseOf :: String -> JVal -> JVal -> [JVal] -> JVal
caseOf rep scrut b alts=JObj [("e",JStr "case"),("scrut",scrut),("binder",binder b rep)
  ,("alt_type",JObj [("t",JStr "prim"),("rep",JStr rep)]),("alts",JArr alts)]
closure :: String -> String -> [JVal] -> [JVal] -> JVal -> JVal
closure rep update free args expression=JObj [("kind",JStr "closure"),("update",JStr update),("ccs",JStr "dont-care")
  ,("free",JArr free),("args",JArr (map (`binder` "word") args)),("type_reps",JArr [JStr rep]),("body",expression)]
joinBody :: String -> Bool -> String -> [JVal] -> [JVal] -> JVal
joinBody tag recursive update free actuals=JObj [("e",JStr tag),("rec",JBool recursive)
  ,("binds",JArr [JObj [("binder",binder join "lifted"),("rhs",closure "word" update free [z] (operation "plusWord#" [var z,var y]))]])
  ,("body",caseOf "int" (operation "eqWord#" [var x,number "0"]) condition
    [alternative defaultCon (branch "plusWord#" positive),alternative
      (JObj [("c",JStr "lit"),("lit",JObj [("l",JStr "number"),("type",JStr "int"),("value",JStr "1")])]) (branch "minusWord#" zero)])]
  where branch name temporary=caseOf "word" (operation name [var x,number "1"]) temporary
          [alternative defaultCon (app join [if a==positive then var temporary else var a | a <- actuals])]
original :: JVal
original=joinBody "let-no-escape" False "jumped-to" [y] [positive]
document :: [JVal] -> JVal -> JVal
document=documentResult "word"
documentResult :: String -> [JVal] -> JVal -> JVal
documentResult rep args expression=JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft"),("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr []),("producer",JNull),("profile",JNull)
  ,("requires",JArr []),("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False),("binds",JArr
    [JObj [("binder",JObj [("id",JObj [("entity",JStr "binding"),("unit",JStr "main"),("module",JStr "Main")
        ,("name",JStr "rawJoinWord"),("ns",JStr "v")]),("reps",JArr [JStr "lifted"]),("exported",JBool True)])
      ,("rhs",closure rep "reentrant" [] args expression)]])]])]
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

checks :: [(String,Bool)]
checks=
  [("same reader document uniquely selects exact producer",case readAstDoc raw of
      Right ast -> unique (\p -> projectWordJoinPlan wanted method docHash sourceHash ast==Right p) (route method raw)
      Left _ -> False)
  ,("v1 fixed shape/bindings",unique (\p -> aGate (pAdmission p)==planGate && length (pCode p)==38
      && pSlots p==[SlotDecl n 2 TyLong | n <- [2,4,6,8]] && pMethod p==MethodRef "hs/main/Main" "b7"
      && pDocHash p==docHash && pSrcHash p==sourceHash
      && [ids | OLabel _ ids <- pCode p]==[[0,1],[0,1,2,4],[0,1,2,4,6]]
      && (parseJson (encodePlan p) >>= decodePlan)==Right p) (route method raw))
  ,("legacy raw remains outside",case classifyWorker wanted method docHash sourceHash raw of OutsideNativeIR -> True; _ -> False)
  ,("bankX",outside (route (method {msBankX=1}) raw)),("bankY",outside (route (method {msBankY=0}) raw))]
  ++ [("shape refusal "++name,outside (route method (document args expression)))
    | (name,args,expression) <- [("ordinary let",[x,y],joinBody "let" False "jumped-to" [y] [positive])
      ,("recursive",[x,y],joinBody "let-no-escape" True "jumped-to" [y] [positive])
      ,("local reentrant",[x,y],joinBody "let-no-escape" False "reentrant" [y] [positive])
      ,("wrong capture",[x,y],joinBody "let-no-escape" False "jumped-to" [x] [positive])
      ,("formal order",[y,x],original),("missing actual",[x,y],joinBody "let-no-escape" False "jumped-to" [y] [])
      ,("escape",[x,y],app join [])]]
  ++ [("unchanged legacy "++name,case readAstDoc old of
      Right ast -> let previous=classifyWorker wanted method docHash sourceHash old
                  in unique (const True) (Right previous) && same previous (classifyWorkerDoc wanted method docHash sourceHash ast old)
      Left _ -> False) | name <- ["plusWord#","minusWord#","timesWord#","eqWord#"],let old=documentResult (if name=="eqWord#" then "int" else "word") [x,y] (operation name [var x,var y])]
  where raw=document [x,y] original

main :: IO ()
main=do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ")++name)) checks
  if and (map snd checks)
    then putStrLn ("Word join route: "++show (length checks)++" controls passed")
    else exitFailure
