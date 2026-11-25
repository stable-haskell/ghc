-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Targeted typed dispatch regression for the eight newly delivered
-- quotient/remainder source representations. The actual router is imported;
-- no substitute dispatch or lowering is implemented here. Both typed entry
-- points receive readAstDoc of the SAME original raw JVal. Opaque headers
-- satisfy only that AST reader: these are not FullValidation, producer,
-- profile, native-GHC, copied-JAR or v1.13 selection-receipt evidence.
-- Requires shared PlanRoute wiring for all four imported projectors. At the
-- base commit those families are delivered but not wired; parent RED and
-- corrected GREEN, compilation and every control remain UNRUN.
module Main (main) where

import Int64QuotRem (projectInt64QuotRemPlan)
import Jstg.Ast (AstDoc, readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc,
  classifyWorkerDocWithTargets)
import SizedIntQuotRem (projectSizedIntQuotRemPlan)
import SizedWordQuotRem (projectSizedWordQuotRemPlan)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import Word64QuotRem (projectWord64QuotRemPlan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawDivide" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

type Projector = WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan

data Row = Row
  { rName :: String, rRep :: String, rOp :: Op, rSize :: Int
  , rSlots :: [Int], rResultSlot :: Int, rProject :: Projector }

-- Fixed delivered geometry, independent of the router's registrations.
rows :: [Row]
rows =
  [Row "quotInt64#" "int64" OLUDiv 52 signedSlots 10 projectInt64QuotRemPlan
  ,Row "remInt64#" "int64" OLURem 48 signedSlots 10 projectInt64QuotRemPlan
  ,Row "quotWord64#" "word64" OLUDiv 22 wordSlots 6 projectWord64QuotRemPlan
  ,Row "remWord64#" "word64" OLURem 22 wordSlots 6 projectWord64QuotRemPlan]
  ++ [Row (prefix ++ "Int" ++ show width ++ "#") ("int" ++ show width)
        operation size signedSlots 10 projectSizedIntQuotRemPlan
     | width <- [8,16,32 :: Int]
     , (prefix, operation, size) <- [("quot",OLUDiv,64),("rem",OLURem,60)]]
  ++ [Row (prefix ++ "Word" ++ show width ++ "#") ("word" ++ show width)
        operation 32 wordSlots 6 projectSizedWordQuotRemPlan
     | width <- [8,16,32 :: Int]
     , (prefix, operation) <- [("quot",OLUDiv),("rem",OLURem)]]
  where
    signedSlots = [2,4,6,8,10]
    wordSlots = [2,4,6]

local :: String -> String -> JVal
local name ordinal = JObj [("entity",JStr "binding"),("name",JStr name),
  ("ns",JStr "v"),("ord",JNum ordinal)]
x, y, top :: JVal
x = local "x" "0"
y = local "y" "1"
top = JObj [("entity",JStr "binding"),("unit",JStr "main"),
  ("module",JStr "Main"),("name",JStr "rawDivide"),("ns",JStr "v")]

-- Opaque header values satisfy the AST reader only: no schema/profile claim.
document :: String -> String -> [JVal] -> JVal
document rep primitive operands = JObj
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
        ,("args",JArr [JObj [("id",ident),("reps",JArr [JStr rep])] | ident <- [x,y]])
        ,("type_reps",JArr [JStr rep])
        ,("body",JObj [("e",JStr "op")
          ,("op",JObj [("k",JStr "primop"),("name",JStr primitive)])
          ,("args",JArr [JObj [("var",ident)] | ident <- operands])
          ,("result_reps",JArr [JStr rep])])])]])]])]

same :: Plan -> LaneVerdict -> Bool
same expected (UniqueAdmitted actual) = actual == expected
same _ _ = False
outside :: LaneVerdict -> Bool
outside OutsideNativeIR = True
outside _ = False

-- Inspect the actual word-bank read sites, regardless of each family's
-- between-read normalization. The result-bank store is not a read site.
bankReads :: [Op] -> [Integer]
bankReads (OALoad 1 : OGetField : OLdcInt bank : OLALoad : rest) = bank : bankReads rest
bankReads (_ : rest) = bankReads rest
bankReads [] = []

accepted :: Row -> [JVal] -> Integer -> Integer -> Bool
accepted row operands firstBank secondBank =
  let raw = document (rRep row) (rName row) operands
  in case readAstDoc raw of
    Left _ -> False
    Right ast -> case rProject row wanted method docHash sourceHash ast of
      Left _ -> False
      Right plan -> validatePlan plan == Right ()
        && same plan (classifyWorkerDoc wanted method docHash sourceHash ast raw)
        && same plan (classifyWorkerDocWithTargets wanted method docHash sourceHash
             (\_ -> error "direct quot/rem route must not resolve a callee") ast raw)
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV113
        && pWorker plan == WorkerIdent "main" "Main" "rawDivide" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pReserved plan == exactReserved
        && pSlots plan == [SlotDecl slot 2 TyLong | slot <- rSlots row]
        && length (pCode plan) == rSize row
        && take 1 (pCode plan) == [OLabel "entry" [0,1]]
        && bankReads (pCode plan) == [firstBank,secondBank]
        && [op | op <- pCode plan, op == OLUDiv || op == OLURem] == [rOp row]
        && drop (rSize row - 7) (pCode plan) ==
             [OALoad 1,OGetField,OLdcInt 0,OLLoad (rResultSlot row),OLAStore,OLdcInt 2,OIReturn]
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
  [[(rName row ++ " typed route/transport/order " ++ label,
       accepted row operands firstBank secondBank)
    ,(rName row ++ " legacy raw entry remains outside " ++ label,
       outside (classifyWorker wanted method docHash sourceHash
         (document (rRep row) (rName row) operands)))]
  | row <- rows, (label,operands,firstBank,secondBank) <- shapes]
  ++ concat
  [let raw = document (rRep row) (rName row) [x,y]
   in [(rName row ++ " bankX", routeOutside wanted (method {msBankX=1}) docHash sourceHash raw)
      ,(rName row ++ " bankY", routeOutside wanted (method {msBankY=2}) docHash sourceHash raw)
      ,(rName row ++ " exact wanted identity", routeOutside (wanted {wwName="missing"}) method docHash sourceHash raw)
      ,(rName row ++ " method owner", routeOutside wanted (method {msOwner="hs/other/Main"}) docHash sourceHash raw)
      ,(rName row ++ " method name", routeOutside wanted (method {msName="b07"}) docHash sourceHash raw)
      ,(rName row ++ " document hash", routeOutside wanted method "bad" sourceHash raw)
      ,(rName row ++ " source hash", routeOutside wanted method docHash "bad" raw)
      ,(rName row ++ " unknown primitive", mutant raw (bodyPath ++ [Key "op",Key "name"]) (JStr "unknownQuotRem#"))
      ,(rName row ++ " foreign ordinal", mutant raw (bodyPath ++ [Key "args",At 0,Key "var",Key "ord"]) (JNum "9"))
      ,(rName row ++ " qualified operand", mutant raw (bodyPath ++ [Key "args",At 0,Key "var"]) top)
      ,(rName row ++ " formal representation", mutant raw (rhsPath ++ [Key "args",At 0,Key "reps"]) (JArr [JStr "addr"]))
      ,(rName row ++ " body result representation", mutant raw (bodyPath ++ [Key "result_reps"]) (JArr [JStr "addr"]))
      ,(rName row ++ " closure result representation", mutant raw (rhsPath ++ [Key "type_reps"]) (JArr [JStr "addr"]))
      ,(rName row ++ " capture", mutant raw (rhsPath ++ [Key "free"]) (JArr [local "captured" "2"]))
      ,(rName row ++ " updatable", mutant raw (rhsPath ++ [Key "update"]) (JStr "updatable"))]
  | row <- rows]
  -- Keep the operation fixed while relabelling ALL input/result reps. Such
  -- a document must not be captured by another width/signedness or legacy
  -- Int#/Word# family merely because all representations use LONG storage.
  ++ [(rName row ++ " rejects relabelled " ++ wrong,
       routeOutside wanted method docHash sourceHash (document wrong (rName row) [x,y]))
     | row <- rows
     , wrong <- ["int","word","int64","word64","int8","int16","int32","word8","word16","word32"]
     , wrong /= rRep row]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if all snd checks
    then putStrLn ("Quot/rem family routes: " ++ show (length checks) ++ " controls passed")
    else exitFailure
