-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Synthetic source-admission, physical-plan and independent signed-width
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
lit :: String -> String -> JVal
lit rep value = JObj [("lit",JObj [("l",JStr "number"),("type",JStr rep),("value",JStr value)])]
entryWithFormal :: String -> String -> JVal -> String -> [JVal] -> JVal
entryWithFormal name rep formalValue op operands = JObj
  [("binder",JObj [("exported",JBool True),("id",topIdFor name),("reps",JArr [JStr "lifted"])]),
   ("rhs",JObj [("args",JArr [formalValue]),("body",JObj [("args",JArr operands),("e",JStr "op"),
     ("op",JObj [("k",JStr "primop"),("name",JStr op)]),("result_reps",JArr [JStr rep])]),
     ("ccs",JStr "dont-care"),("free",JArr []),("kind",JStr "closure"),
     ("type_reps",JArr [JStr rep]),("update",JStr "reentrant")])]
entry :: String -> String -> String -> [JVal] -> JVal
entry name rep op operands = entryWithFormal name rep (JObj [("id",formalId),("reps",JArr [JStr rep])]) op operands
document :: String -> String -> String -> [JVal] -> JVal
document name rep op operands = JObj [("bindings",JArr [entry name rep op operands])]
documentRep :: String -> String -> String -> [JVal] -> JVal
documentRep rep name op operands = JObj [("bindings",JArr [
  entryWithFormal name rep (JObj [("id",formalId),("reps",JArr [JStr rep])]) op operands])]

extraFormalDocument :: String -> String -> String -> [JVal] -> JVal
extraFormalDocument name rep op operands = JObj
  [("bindings", JArr [entryWithFormal name rep
    (JObj [("id", formalId), ("reps", JArr [JStr rep]), ("exported", JBool True)])
    op operands])]
projectFor :: String -> JVal -> Either String Plan
projectFor name = projectSizedIntArithmeticLiteral (wantedFor name) method docHash sourceHash
refused :: Either String a -> Bool
refused (Left _) = True
refused _ = False
roundTrip :: Plan -> Bool
roundTrip p = case parseJson (encodePlan p) >>= decodePlan of
  Right q -> q == p && validatePlan q == Right ()
  Left _ -> False

expectedCode :: Op -> Int -> Bool -> Integer -> [Op]
expectedCode physical width literalFirst number = [OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
  ++ (if literalFirst then [OLdcLong number, OLLoad 2] else [OLLoad 2, OLdcLong number])
  ++ [physical, OLdcInt (toInteger (64-width)), OLShl, OLdcInt (toInteger (64-width)), OLShr, OLStore 4,
      OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
signed :: Int -> Integer -> Integer
signed width n = let modulus = 2 ^ width; sign = modulus `div` 2
                     bits = n `mod` modulus
                 in if bits >= sign then bits - modulus else bits

data Operation = Operation String String Int Op (Integer -> Integer -> Integer)
operations :: [Operation]
operations = [ Operation "int8" "plusInt8#" 8 OLAdd (+), Operation "int8" "subInt8#" 8 OLSub (-)
             , Operation "int8" "timesInt8#" 8 OLMul (*)
             , Operation "int16" "plusInt16#" 16 OLAdd (+), Operation "int16" "subInt16#" 16 OLSub (-)
             , Operation "int16" "timesInt16#" 16 OLMul (*)
             , Operation "int32" "plusInt32#" 32 OLAdd (+), Operation "int32" "subInt32#" 32 OLSub (-)
             , Operation "int32" "timesInt32#" 32 OLMul (*) ]
workerFor :: String -> String
workerFor "plusInt8#" = "rawPlusInt8Lit"
workerFor "subInt8#" = "rawSubInt8Lit"
workerFor "timesInt8#" = "rawTimesInt8Lit"
workerFor "plusInt16#" = "rawPlusInt16Lit"
workerFor "subInt16#" = "rawSubInt16Lit"
workerFor "timesInt16#" = "rawTimesInt16Lit"
workerFor "plusInt32#" = "rawPlusInt32Lit"
workerFor "subInt32#" = "rawSubInt32Lit"
workerFor "timesInt32#" = "rawTimesInt32Lit"
workerFor _ = "unknown"

boundaries :: Int -> [Integer]
boundaries 8 = [-128,-127,-1,0,1,3,7,126,127]
boundaries 16 = [-32768,-32767,-1,0,1,32766,32767]
boundaries _ = [-2147483648,-2147483647,-1,0,1,2147483646,2147483647]

inputs :: Int -> [Integer]
inputs 8 = [-128,-127,-1,0,1,126,127]
inputs 16 = [-32768,-32767,-1,0,1,32766,32767]
inputs _ = [-2147483648,-2147483647,-1,0,1,2147483646,2147483647]

positiveChecks :: [(String,Bool)]
positiveChecks =
  [("direct " ++ name ++ " literal " ++ show literal ++ " input " ++ show input ++ " literal-first " ++ show literalFirst,
    case projectFor worker doc of
      Right p -> pCode p == expectedCode physical width literalFirst literal
        && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV12
        && pWorker p == WorkerIdent "main" "Main" worker "v"
        && pMethod p == MethodRef "hs/main/Main" "b7"
        && pSlots p == [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong]
        && length (pCode p) == 21 && roundTrip p
        && signed width (operation (if literalFirst then literal else input)
                                  (if literalFirst then input else literal)) == expected
      Left _ -> False)
   | Operation rep name width physical operation <- operations
   , literal <- boundaries width
   , input <- inputs width
   , literalFirst <- [False,True]
   , let worker = workerFor name
   , let doc = document worker rep name (if literalFirst then [lit rep (show literal), var formalId]
                                           else [var formalId, lit rep (show literal)])
   , let expected = signed width (operation (if literalFirst then literal else input)
                                                (if literalFirst then input else literal))]
  ++ [("signed byte oracle " ++ show x, signed 8 (x+1) == expected)
     | (x,expected) <- [(-129,-128),(-128,-127),(-1,0),(0,1),(126,127),(127,-128),(128,-127),(255,0),(256,1)]]
  ++ [("signed int16 oracle " ++ show x, signed 16 (x+1) == expected)
     | (x,expected) <- [(-32769,-32768),(-32768,-32767),(-1,0),(0,1),(32766,32767),(32767,-32768),(32768,-32767),(65535,0)]]
  ++ [("signed int32 oracle " ++ show x, signed 32 (x-1) == expected)
     | (x,expected) <- [(-2147483649,2147483646),(-2147483648,2147483647),(-1,-2),(0,-1),(2147483646,2147483645),(2147483647,2147483646),(2147483648,2147483647),(4294967295,-2)]]
  ++ [("fixed v1.2 physical op and limits " ++ name, case projectFor worker (document worker rep name [var formalId,lit rep "1"]) of
       Right p -> length (pCode p) == 21 && length (pCode p) <= limitMaxInstructions
         && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV12
         && pReserved p == exactReserved && validatePlan p == Right ()
       Left _ -> False)
      | Operation rep name _ _ _ <- operations, let worker=workerFor name]

negativeDocs :: [(String,String,JVal)]
negativeDocs =
  [("negate-like other primop refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "negateInt8#" [var formalId,lit "int8" "1"]),
   ("plusWord8# refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "plusWord8#" [var formalId,lit "int8" "1"]),
   ("both vars refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "plusInt8#" [var formalId,var formalId]),
   ("both literals refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "plusInt8#" [lit "int8" "1",lit "int8" "2"]),
   ("negative zero refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "plusInt8#" [var formalId,lit "int8" "-0"]),
   ("plus sign refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "plusInt8#" [var formalId,lit "int8" "+1"]),
   ("leading zero refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "plusInt8#" [var formalId,lit "int8" "01"]),
   ("below range refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "plusInt8#" [var formalId,lit "int8" "-129"]),
   ("above range refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "plusInt8#" [var formalId,lit "int8" "128"]),
   ("wrong formal/result rep refuses","rawPlusInt8Lit",documentRep "int" "rawPlusInt8Lit" "plusInt8#" [var formalId,lit "int" "1"]),
   ("extra formal field refuses","rawPlusInt8Lit",
      extraFormalDocument "rawPlusInt8Lit" "int8" "plusInt8#" [var formalId,lit "int8" "1"])]
  ++ [("Int16 below minimum refuses","rawPlusInt16Lit",document "rawPlusInt16Lit" "int16" "plusInt16#" [var formalId,lit "int16" "-32769"]),
      ("Int16 above maximum refuses","rawPlusInt16Lit",document "rawPlusInt16Lit" "int16" "plusInt16#" [var formalId,lit "int16" "32768"]),
      ("Int16 both vars refuses","rawPlusInt16Lit",document "rawPlusInt16Lit" "int16" "plusInt16#" [var formalId,var formalId]),
      ("Int16 both literals refuses","rawPlusInt16Lit",document "rawPlusInt16Lit" "int16" "plusInt16#" [lit "int16" "1",lit "int16" "2"]),
      ("Int16 negative zero refuses","rawPlusInt16Lit",document "rawPlusInt16Lit" "int16" "plusInt16#" [var formalId,lit "int16" "-0"]),
      ("Int16 leading zero refuses","rawPlusInt16Lit",document "rawPlusInt16Lit" "int16" "plusInt16#" [var formalId,lit "int16" "01"]),
      ("Int16 op with Int8 reps refuses","rawPlusInt16Lit",documentRep "int8" "rawPlusInt16Lit" "plusInt16#" [var formalId,lit "int8" "1"]),
      ("Int8 op with Int16 literal refuses","rawPlusInt8Lit",document "rawPlusInt8Lit" "int8" "plusInt8#" [var formalId,lit "int16" "1"]),
      ("Int16 op with Int8 literal refuses","rawPlusInt16Lit",document "rawPlusInt16Lit" "int16" "plusInt16#" [var formalId,lit "int8" "1"]),
      ("Int32 below minimum refuses","rawPlusInt32Lit",document "rawPlusInt32Lit" "int32" "plusInt32#" [var formalId,lit "int32" "-2147483649"]),
      ("Int32 above maximum refuses","rawPlusInt32Lit",document "rawPlusInt32Lit" "int32" "plusInt32#" [var formalId,lit "int32" "2147483648"]),
      ("Int32 negative zero refuses","rawPlusInt32Lit",document "rawPlusInt32Lit" "int32" "plusInt32#" [var formalId,lit "int32" "-0"]),
      ("Int32 leading zero refuses","rawPlusInt32Lit",document "rawPlusInt32Lit" "int32" "plusInt32#" [var formalId,lit "int32" "01"]),
      ("Int32 plus sign refuses","rawPlusInt32Lit",document "rawPlusInt32Lit" "int32" "plusInt32#" [var formalId,lit "int32" "+1"]),
      ("Int32 Int16 reps refuse","rawPlusInt32Lit",documentRep "int16" "rawPlusInt32Lit" "plusInt32#" [var formalId,lit "int16" "1"]),
      ("Int32 op with Int16 literal refuses","rawPlusInt32Lit",document "rawPlusInt32Lit" "int32" "plusInt32#" [var formalId,lit "int16" "1"]),
      ("Int32 both vars refuses","rawPlusInt32Lit",document "rawPlusInt32Lit" "int32" "plusInt32#" [var formalId,var formalId]),
      ("Int32 both literals refuses","rawPlusInt32Lit",document "rawPlusInt32Lit" "int32" "plusInt32#" [lit "int32" "1",lit "int32" "2"])]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let allChecks = positiveChecks ++ [(name,refused (projectFor worker doc)) | (name,worker,doc)<-negativeDocs]
      disjoint = [ ("binary Int8 var-var lane refuses literal",refused
        (Binary.projectInt8ArithmeticPlan (wantedFor "rawPlusInt8Lit") method docHash sourceHash
          (document "rawPlusInt8Lit" "int8" "plusInt8#" [var formalId,lit "int8" "1"]))) ]
      checks = allChecks ++ disjoint
      failures = [name | (name,ok)<-checks,not ok]
  mapM_ (\(name,ok) -> if ok then putStrLn ("PASS "++name) else hPutStrLn stderr ("FAIL "++name)) checks
  if null failures then putStrLn ("SizedIntArithmeticLiteralCheck: "++show (length checks)++" checks passed") else exitFailure
