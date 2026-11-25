-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Synthetic typed-route controls, not producer/FullValidation evidence.
-- Both classifiers receive readAstDoc of the SAME original raw document.
-- Positive controls require Muse's shared IntQuotRem typed-route wiring;
-- this checker supplies no substitute dispatcher. Compilation/execution UNRUN.
module Main (main) where

import IntQuotRem (projectIntQuotRemPlan)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc,
  classifyWorkerDocWithTargets)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawDivide" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj [("entity",JStr "binding"),("name",JStr name),
  ("ns",JStr "v"),("ord",JNum ordinal)]
x, y, top :: JVal
x = local "x" "0"
y = local "y" "1"
top = JObj [("entity",JStr "binding"),("unit",JStr "main"),
  ("module",JStr "Main"),("name",JStr "rawDivide"),("ns",JStr "v")]

-- Opaque header values satisfy the AST reader only: no schema/profile claim.
document :: String -> [JVal] -> JVal
document primitive operands = JObj
  [("format",JStr "jstg"),("version",JStr "2.2-draft")
  ,("module",JObj [("unit",JStr "main"),("name",JStr "Main")])
  ,("interface",JNull),("opt",JStr "O1"),("opt_flags",JArr [])
  ,("producer",JNull),("profile",JNull),("requires",JArr [])
  ,("constructors",JArr []),("tycons",JArr []),("externals",JArr [])
  ,("bindings",JArr [JObj [("kind",JStr "bind"),("rec",JBool False)
    ,("binds",JArr [JObj [("binder",JObj [("id",top),
        ("reps",JArr [JStr "lifted"]),("exported",JBool False)])
      ,("rhs",JObj [("kind",JStr "closure"),("update",JStr "reentrant")
        ,("ccs",JStr "dont-care"),("free",JArr [])
        ,("args",JArr [JObj [("id",ident),("reps",JArr [JStr "int"])] | ident <- [x,y]])
        ,("type_reps",JArr [JStr "int"])
        ,("body",JObj [("e",JStr "op")
          ,("op",JObj [("k",JStr "primop"),("name",JStr primitive)])
          ,("args",JArr [JObj [("var",ident)] | ident <- operands])
          ,("result_reps",JArr [JStr "int"])])])]])]])]

same :: Plan -> LaneVerdict -> Bool
same expected (UniqueAdmitted actual) = actual == expected
same _ _ = False
outside :: LaneVerdict -> Bool
outside OutsideNativeIR = True
outside _ = False

accepted :: String -> Op -> Int -> [JVal] -> Integer -> Integer -> Bool
accepted primitive operation size operands firstBank secondBank =
  let raw = document primitive operands
  in case readAstDoc raw of
    Left _ -> False
    Right ast -> case projectIntQuotRemPlan wanted method docHash sourceHash ast of
      Left _ -> False
      Right plan -> validatePlan plan == Right ()
        && same plan (classifyWorkerDoc wanted method docHash sourceHash ast raw)
        && same plan (classifyWorkerDocWithTargets wanted method docHash sourceHash
             (\_ -> error "direct quotient/remainder must not resolve a callee") ast raw)
        && aGate (pAdmission plan) == planGateV113
        && pWorker plan == WorkerIdent "main" "Main" "rawDivide" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pSlots plan == [SlotDecl slot 2 TyLong | slot <- [2,4,6,8,10]]
        && length (pCode plan) == size
        && take 11 (pCode plan) == [OLabel "entry" [0,1],
             OALoad 1,OGetField,OLdcInt firstBank,OLALoad,OLStore 2,
             OALoad 1,OGetField,OLdcInt secondBank,OLALoad,OLStore 4]
        && [op | op <- pCode plan, op == OLUDiv || op == OLURem] == [operation]
        && drop (size - 7) (pCode plan) ==
             [OALoad 1,OGetField,OLdcInt 0,OLLoad 10,OLAStore,OLdcInt 2,OIReturn]
        && (parseJson (encodePlan plan) >>= decodePlan) == Right plan

routeOutside :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Bool
routeOutside selected target dh sh raw = case readAstDoc raw of
  Left _ -> False -- A malformed synthetic fixture must not pass as route refusal.
  Right ast -> outside (classifyWorkerDoc selected target dh sh ast raw)
    && outside (classifyWorkerDocWithTargets selected target dh sh
         (\_ -> error "non-call refusal must not resolve a callee") ast raw)

data Step = Key String | At Int
alter :: [Step] -> JVal -> JVal -> Either String JVal
alter [] replacement _ = Right replacement
alter (Key name : rest) replacement (JObj fields)
  | length [() | (key,_) <- fields, key == name] == 1 =
      JObj <$> mapM change fields
  where change (key,val)
          | key == name = (\new -> (key,new)) <$> alter rest replacement val
          | otherwise = Right (key,val)
alter (At index : rest) replacement (JArr values)
  | index >= 0 && index < length values = JArr <$> mapM change (zip [0..] values)
  where change (position,val)
          | position == index = alter rest replacement val
          | otherwise = Right val
alter _ _ _ = Left "mutant path absent or duplicated"

rhsPath, bodyPath :: [Step]
rhsPath = [Key "bindings",At 0,Key "binds",At 0,Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
mutant :: JVal -> [Step] -> JVal -> Bool
mutant raw path replacement = case alter path replacement raw of
  Left _ -> False
  Right changed -> routeOutside wanted method docHash sourceHash changed

shapes :: [(String,[JVal],Integer,Integer)]
shapes = [("xy",[x,y],0,1),("yx",[y,x],1,0),
          ("xx",[x,x],0,0),("yy",[y,y],1,1)]

checks :: [(String,Bool)]
checks = concat
  [[(primitive ++ " typed route/transport/order " ++ label,
       accepted primitive operation size operands firstBank secondBank)
    ,(primitive ++ " legacy raw path outside " ++ label,
       outside (classifyWorker wanted method docHash sourceHash (document primitive operands)))]
  | (primitive,operation,size) <- [("quotInt#",OLUDiv,52),("remInt#",OLURem,48)]
  , (label,operands,firstBank,secondBank) <- shapes]
  ++ concat
  [let raw = document primitive [x,y]
   in [(primitive ++ " bankX", routeOutside wanted (method {msBankX=1}) docHash sourceHash raw)
      ,(primitive ++ " bankY", routeOutside wanted (method {msBankY=2}) docHash sourceHash raw)
      ,(primitive ++ " exact wanted identity", routeOutside (wanted {wwName="missing"}) method docHash sourceHash raw)
      ,(primitive ++ " method owner", routeOutside wanted (method {msOwner="hs/other/Main"}) docHash sourceHash raw)
      ,(primitive ++ " malformed source hash", routeOutside wanted method docHash "bad" raw)
      ,(primitive ++ " unsupported primitive", mutant raw (bodyPath ++ [Key "op",Key "name"]) (JStr "unknown#"))
      ,(primitive ++ " foreign operand ordinal", mutant raw (bodyPath ++ [Key "args",At 0,Key "var",Key "ord"]) (JNum "9"))
      ,(primitive ++ " wrong result bank", mutant raw (bodyPath ++ [Key "result_reps"]) (JArr [JStr "word"]))
      ,(primitive ++ " wrong formal bank", mutant raw (rhsPath ++ [Key "args",At 0,Key "reps"]) (JArr [JStr "word"]))
      ,(primitive ++ " capture", mutant raw (rhsPath ++ [Key "free"]) (JArr [local "captured" "2"]))
      ,(primitive ++ " updatable", mutant raw (rhsPath ++ [Key "update"]) (JStr "updatable"))]
  | primitive <- ["quotInt#","remInt#"]]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("Int quot/rem route: " ++ show (length checks) ++ " controls passed")
    else exitFailure
