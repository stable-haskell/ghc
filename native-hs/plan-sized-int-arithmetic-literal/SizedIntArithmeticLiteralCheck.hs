-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Synthetic source-admission, physical-plan and independent signed-byte
-- oracle checks. They are not frontend capture or runtime qualification.
-- Future strict build uses the bounded native-hs source-check driver with
-- plan-sized-int-arithmetic-literal, plan-model, jstg-reader/jstg-lowerer,
-- worker-encoder and plan-int8-arithmetic on the include path. GHC/native/JAR
-- execution is UNRUN.
module Main (main) where

import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import SizedIntArithmeticLiteral (projectSizedIntArithmeticLiteral)
import qualified Int8Arithmetic as Binary (projectInt8ArithmeticPlan)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

wantedFor :: String -> WantedWorker
wantedFor name = WantedWorker "main" "Main" name "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
local :: String -> String -> JVal
local name ordinal = JObj [("entity",JStr "binding"),("name",JStr name),("ns",JStr "v"),("ord",JNum ordinal)]
formalId :: JVal
formalId = local "x" "0"
topIdFor :: String -> JVal
topIdFor name = JObj [("entity",JStr "binding"),("module",JStr "Main"),("name",JStr name),("ns",JStr "v"),("unit",JStr "main")]
var :: JVal -> JVal
var ident = JObj [("var",ident)]
lit :: String -> JVal
lit value = JObj [("lit",JObj [("l",JStr "number"),("type",JStr "int8"),("value",JStr value)])]
entryWithFormal :: String -> JVal -> String -> [JVal] -> JVal
entryWithFormal name formalValue op operands = JObj
  [("binder",JObj [("exported",JBool True),("id",topIdFor name),("reps",JArr [JStr "lifted"])]),
   ("rhs",JObj [("args",JArr [formalValue]),("body",JObj [("args",JArr operands),("e",JStr "op"),
     ("op",JObj [("k",JStr "primop"),("name",JStr op)]),("result_reps",JArr [JStr "int8"])]),
     ("ccs",JStr "dont-care"),("free",JArr []),("kind",JStr "closure"),
     ("type_reps",JArr [JStr "int8"]),("update",JStr "reentrant")])]
entry :: String -> String -> [JVal] -> JVal
entry name op operands = entryWithFormal name (JObj [("id",formalId),("reps",JArr [JStr "int8"])]) op operands
document :: String -> String -> [JVal] -> JVal
document name op operands = JObj [("bindings",JArr [entry name op operands])]
documentRep :: String -> String -> String -> [JVal] -> JVal
documentRep rep name op operands = JObj [("bindings",JArr [
  entryWithFormal name (JObj [("id",formalId),("reps",JArr [JStr rep])]) op operands])]
projectFor :: String -> JVal -> Either String Plan
projectFor name = projectSizedIntArithmeticLiteral (wantedFor name) method docHash sourceHash
refused :: Either String a -> Bool
refused (Left _) = True
refused _ = False
roundTrip :: Plan -> Bool
roundTrip p = case parseJson (encodePlan p) >>= decodePlan of
  Right q -> q == p && validatePlan q == Right ()
  Left _ -> False

expectedCode :: Op -> Bool -> Integer -> [Op]
expectedCode physical literalFirst number = [OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
  ++ (if literalFirst then [OLdcLong number, OLLoad 2] else [OLLoad 2, OLdcLong number])
  ++ [physical, OLdcInt 56, OLShl, OLdcInt 56, OLShr, OLStore 4,
      OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
signed8 :: Integer -> Integer
signed8 n = let byte = n `mod` 256 in if byte >= 128 then byte - 256 else byte

data Operation = Operation String Op (Integer -> Integer -> Integer)
operations :: [Operation]
operations = [Operation "plusInt8#" OLAdd (+), Operation "subInt8#" OLSub (-), Operation "timesInt8#" OLMul (*)]
workerFor :: String -> String
workerFor "plusInt8#" = "rawPlusInt8Lit"
workerFor "subInt8#" = "rawSubInt8Lit"
workerFor "timesInt8#" = "rawTimesInt8Lit"
workerFor _ = "unknown"

positiveChecks :: [(String,Bool)]
positiveChecks =
  [("direct " ++ name ++ " literal " ++ show literal ++ " input " ++ show input ++ " literal-first " ++ show literalFirst,
    case projectFor worker doc of
      Right p -> pCode p == expectedCode physical literalFirst literal
        && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV12
        && pWorker p == WorkerIdent "main" "Main" worker "v"
        && pMethod p == MethodRef "hs/main/Main" "b7"
        && pSlots p == [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong]
        && length (pCode p) == 21 && roundTrip p
        && signed8 (operation (if literalFirst then literal else input)
                         (if literalFirst then input else literal)) == expected
      Left _ -> False)
   | Operation name physical operation <- operations
   , literal <- [-128,-127,-1,0,1,3,7,126,127]
   , input <- [-128,-127,-1,0,1,126,127]
   , literalFirst <- [False,True]
   , let worker = workerFor name
   , let doc = document worker name (if literalFirst then [lit (show literal), var formalId]
                                      else [var formalId, lit (show literal)])
   , let expected = signed8 (operation (if literalFirst then literal else input)
                                        (if literalFirst then input else literal))]
  ++ [("signed byte oracle " ++ show x, signed8 (x+1) == expected)
     | (x,expected) <- [(-129,-128),(-128,-127),(-1,0),(0,1),(126,127),(127,-128),(128,-127),(255,0),(256,1)]]
  ++ [("fixed v1.2 physical op and limits " ++ name, case projectFor worker (document worker name [var formalId,lit "1"]) of
       Right p -> length (pCode p) == 21 && length (pCode p) <= limitMaxInstructions
         && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV12
         && pReserved p == exactReserved && validatePlan p == Right ()
       Left _ -> False)
      | Operation name _ _ <- operations, let worker=workerFor name]

negativeDocs :: [(String,JVal)]
negativeDocs =
  [("negate-like other primop refuses",document "rawPlusInt8Lit" "negateInt8#" [var formalId,lit "1"]),
   ("plusWord8# refuses",document "rawPlusInt8Lit" "plusWord8#" [var formalId,lit "1"]),
   ("both vars refuses",document "rawPlusInt8Lit" "plusInt8#" [var formalId,var formalId]),
   ("both literals refuses",document "rawPlusInt8Lit" "plusInt8#" [lit "1",lit "2"]),
   ("negative zero refuses",document "rawPlusInt8Lit" "plusInt8#" [var formalId,lit "-0"]),
   ("plus sign refuses",document "rawPlusInt8Lit" "plusInt8#" [var formalId,lit "+1"]),
   ("leading zero refuses",document "rawPlusInt8Lit" "plusInt8#" [var formalId,lit "01"]),
   ("below range refuses",document "rawPlusInt8Lit" "plusInt8#" [var formalId,lit "-129"]),
   ("above range refuses",document "rawPlusInt8Lit" "plusInt8#" [var formalId,lit "128"]),
   ("wrong formal/result rep refuses",documentRep "int" "rawPlusInt8Lit" "plusInt8#" [var formalId,lit "1"]),
   ("extra formal field refuses",JObj [("bindings",JArr [entryWithFormal "rawPlusInt8Lit"
      (JObj [("id",formalId),("reps",JArr [JStr "int8"]),("exported",JBool True)])
      "plusInt8#" [var formalId,lit "1"])])]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let allChecks = positiveChecks ++ [(name,refused (projectFor "rawPlusInt8Lit" doc)) | (name,doc)<-negativeDocs]
      disjoint = [ ("binary Int8 var-var lane refuses literal",refused
        (Binary.projectInt8ArithmeticPlan (wantedFor "rawPlusInt8Lit") method docHash sourceHash
          (document "rawPlusInt8Lit" "plusInt8#" [var formalId,lit "1"]))) ]
      checks = allChecks ++ disjoint
      failures = [name | (name,ok)<-checks,not ok]
  mapM_ (\(name,ok) -> if ok then putStrLn ("PASS "++name) else hPutStrLn stderr ("FAIL "++name)) checks
  if null failures then putStrLn ("SizedIntArithmeticLiteralCheck: "++show (length checks)++" checks passed") else exitFailure
