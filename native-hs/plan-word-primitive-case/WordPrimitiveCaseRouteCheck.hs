-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Synthetic same-document reader/classifier regression. readAstDoc is not
-- full canonical/schema/source admission. Actual capture remains BET/UNRUN.
-- Requires Root's additive WordPrimitiveCase PlanRoute import/typed outcome;
-- no substitute router lives here. All Haskell/native/JAR execution UNRUN.
module Main (main) where

import WordPrimitiveCase (projectWordPrimitiveCasePlan)
import Jstg.Ast (readAstDoc, AstDoc (..))
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawChooseWord" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash=replicate 64 'a'
sourceHash=replicate 64 'b'
local :: String -> Integer -> JVal
local name ordinal=JObj [("entity",JStr "binding"),("name",JStr name),("ns",JStr "v"),("ord",JNum (show ordinal))]
global :: JVal
global=JObj [("entity",JStr "binding"),("unit",JStr "main"),("module",JStr "Main"),("name",JStr "rawChooseWord"),("ns",JStr "v")]
binder :: JVal -> String -> JVal
binder ident rep=JObj [("id",ident),("reps",JArr [JStr rep])]
number :: String -> JVal
number text=JObj [("l",JStr "number"),("type",JStr "word"),("value",JStr text)]
literal :: String -> JVal
literal text=JObj [("e",JStr "lit"),("lit",number text)]
arm :: JVal -> String -> JVal
arm con value=JObj [("con",con),("binders",JArr []),("rhs",literal value)]
defaultArm, firstArm, secondArm :: JVal
defaultArm=arm (JObj [("c",JStr "default")]) "1"
firstArm=arm (JObj [("c",JStr "lit"),("lit",number "0")]) "18446744073709551615"
secondArm=arm (JObj [("c",JStr "lit"),("lit",number "18446744073709551615")]) "9223372036854775808"
choose :: [JVal] -> JVal
choose alternatives=JObj [("e",JStr "case")
  ,("scrut",JObj [("e",JStr "app"),("fun",local "x" 0),("args",JArr [])])
  ,("binder",binder (local "scrut" 1) "word"),("alt_type",JObj [("t",JStr "prim"),("rep",JStr "word")])
  ,("alts",JArr alternatives)]
originalBody :: JVal
originalBody=choose [defaultArm,firstArm,secondArm]
operation :: String -> Int -> JVal
operation name arity=JObj [("e",JStr "op"),("op",JObj [("k",JStr "primop"),("name",JStr name)])
  ,("args",JArr [JObj [("var",ident)] | ident <- take arity [local "x" 0,local "y" 2]])
  ,("result_reps",JArr [JStr "word"])]
-- Full reader envelope; opaque headers do not claim full validation.
document :: Int -> JVal -> JVal
document arity expression=JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft")
  ,("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr []),("producer",JNull),("profile",JNull)
  ,("requires",JArr []),("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False),("binds",JArr
      [JObj [("binder",JObj [("id",global),("reps",JArr [JStr "lifted"]),("exported",JBool True)])
        ,("rhs",JObj [("kind",JStr "closure"),("update",JStr "reentrant"),("ccs",JStr "dont-care")
          ,("free",JArr []),("args",JArr [binder ident "word" | ident <- take arity [local "x" 0,local "y" 2]])
          ,("type_reps",JArr [JStr "word"]),("body",expression)])]])]])]
route :: MethodSpec -> JVal -> Either String LaneVerdict
route target raw=do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc wanted target docHash sourceHash ast raw)
unique :: (Plan -> Bool) -> Either String LaneVerdict -> Bool
unique test (Right (UniqueAdmitted plan))=validatePlan plan==Right () && test plan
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
  [("same actual document uniquely routes exact producer",case readAstDoc raw of
      Right ast -> unique (\p -> projectWordPrimitiveCasePlan wanted method docHash sourceHash ast==Right p) (route method raw)
      Left _ -> False)
  ,("v1 fixed wire and complete binding",unique (\p -> aGate (pAdmission p)==planGate && length (pCode p)==32
      && pWorker p==WorkerIdent "main" "Main" "rawChooseWord" "v" && pMethod p==MethodRef "hs/main/Main" "b7"
      && pDocHash p==docHash && pSrcHash p==sourceHash && pSlots p==[SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong]
      && [ids | OLabel _ ids <- pCode p]==[[0,1],[0,1,2],[0,1,2],[0,1,2,4]]
      && (parseJson (encodePlan p) >>= decodePlan)==Right p) (route method raw))
  ,("legacy raw-only stays outside",case classifyWorker wanted method docHash sourceHash raw of OutsideNativeIR -> True; _ -> False)
  ,("no typed worker means no fallback",case readAstDoc raw of
      Right ast -> outside (Right (classifyWorkerDoc wanted method docHash sourceHash (ast {astItems=[]}) raw))
      Left _ -> False)
  ,("bankX refusal",outside (route (method {msBankX=1}) raw))
  ,("bankY refusal",outside (route (method {msBankY=0}) raw))
  ,("DEFAULT last refused",outside (route method (document 1 (choose [firstArm,secondArm,defaultArm]))))
  ,("DEFAULT middle refused",outside (route method (document 1 (choose [firstArm,defaultArm,secondArm]))))
  ,("same tag refused",outside (route method (document 1 (choose [defaultArm,firstArm,firstArm]))))
  ,("missing arm refused",outside (route method (document 1 (choose [defaultArm,firstArm]))))
  ,("extra formal refused",outside (route method (document 2 originalBody)))
  ,("unary literal is outside",outside (route method (document 1 (literal "42"))))]
  ++ [("legacy exact verdict "++name,case readAstDoc old of
      Right ast -> let previous=classifyWorker wanted method docHash sourceHash old
                  in unique (const True) (Right previous) && same previous (classifyWorkerDoc wanted method docHash sourceHash ast old)
      Left _ -> False) | (name,arity) <- [("plusWord#",2),("minusWord#",2),("timesWord#",2),("not#",1)],let old=document arity (operation name arity)]
  ++ [("deliberate typed/raw conflict ambiguous",case readAstDoc raw of
      Right ast -> case classifyWorkerDoc wanted method docHash sourceHash ast legacy of AmbiguousLanes -> True; _ -> False
      Left _ -> False)]
  where
    raw=document 1 originalBody
    legacy=document 2 (operation "plusWord#" 2)

main :: IO ()
main=do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ")++name)) checks
  if and (map snd checks)
    then putStrLn ("Word primitive case route: "++show (length checks)++" controls passed")
    else exitFailure
