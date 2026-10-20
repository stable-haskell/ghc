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

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawPlusInt8Lit" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
local :: String -> String -> JVal
local name ordinal = JObj [("entity",JStr "binding"),("name",JStr name),("ns",JStr "v"),("ord",JNum ordinal)]
formalId, topId :: JVal
formalId = local "x" "0"
topId = JObj [("entity",JStr "binding"),("module",JStr "Main"),("name",JStr "rawPlusInt8Lit"),("ns",JStr "v"),("unit",JStr "main")]
var :: JVal -> JVal
var ident = JObj [("var",ident)]
arg :: JVal -> JVal
arg ident = JObj [("id",ident),("reps",JArr [JStr "int8"])]
lit :: String -> JVal
lit value = JObj [("lit",JObj [("l",JStr "number"),("type",JStr "int8"),("value",JStr value)])]
entryWithFormal :: JVal -> String -> String -> [JVal] -> JVal
entryWithFormal formalValue rep op operands = JObj
  [("binder",JObj [("exported",JBool True),("id",topId),("reps",JArr [JStr "lifted"])]),
   ("rhs",JObj [("args",JArr [formalValue]),("body",JObj [("args",JArr operands),("e",JStr "op"),
     ("op",JObj [("k",JStr "primop"),("name",JStr op)]),("result_reps",JArr [JStr rep])]),
     ("ccs",JStr "dont-care"),("free",JArr []),("kind",JStr "closure"),
     ("type_reps",JArr [JStr rep]),("update",JStr "reentrant")])]
entryRep :: String -> String -> [JVal] -> JVal
entryRep rep = entryWithFormal (JObj [("id",formalId),("reps",JArr [JStr rep])]) rep
entry :: String -> [JVal] -> JVal
entry = entryRep "int8"
document :: String -> [JVal] -> JVal
document op operands = JObj [("bindings",JArr [entry op operands])]
documentRep :: String -> String -> [JVal] -> JVal
documentRep rep op operands = JObj [("bindings",JArr [entryRep rep op operands])]
base :: JVal
base = document "plusInt8#" [var formalId,lit "1"]
project :: JVal -> Either String Plan
project = projectSizedIntArithmeticLiteral wanted method docHash sourceHash
refused :: Either String a -> Bool
refused (Left _) = True
refused _ = False
roundTrip :: Plan -> Bool
roundTrip p = case parseJson (encodePlan p) >>= decodePlan of
  Right q -> q == p && validatePlan q == Right ()
  Left _ -> False

expectedCode :: [Op]
expectedCode = [OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2,
  OLLoad 2, OLdcLong 1, OLAdd, OLdcInt 56, OLShl, OLdcInt 56, OLShr, OLStore 4,
  OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
signed8 :: Integer -> Integer
signed8 n = let byte = n `mod` 256 in if byte >= 128 then byte - 256 else byte

positiveChecks :: [(String,Bool)]
positiveChecks =
  [("direct plusInt8# literal " ++ show n, case project (document "plusInt8#" [var formalId,lit (show n)]) of
      Right p -> pCode p == expectedCode && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV12
        && pWorker p == WorkerIdent "main" "Main" "rawPlusInt8Lit" "v"
        && pMethod p == MethodRef "hs/main/Main" "b7" && pSlots p == [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong]
        && length (pCode p) == 21 && roundTrip p
      Left _ -> False)
    | n <- [-128,-127,-1,0,1,7,126,127]]
  ++ [("signed byte oracle " ++ show x, signed8 (x+1) == expected)
     | (x,expected) <- [(-129,-128),(-128,-127),(-1,0),(0,1),(126,127),(127,-128),(128,-127),(255,0),(256,1)]]
  ++ [("fixed physical op and limits", case project base of
       Right p -> length (pCode p) == 21 && length (pCode p) <= limitMaxInstructions
         && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV12
         && pReserved p == exactReserved && validatePlan p == Right ()
       Left _ -> False)]

negativeDocs :: [(String,JVal)]
negativeDocs =
  [("subInt8# refuses",document "subInt8#" [var formalId,lit "1"]),
   ("timesInt8# refuses",document "timesInt8#" [var formalId,lit "1"]),
   ("plusWord8# refuses",document "plusWord8#" [var formalId,lit "1"]),
   ("plusInt8# both vars refuses",document "plusInt8#" [var formalId,var formalId]),
   ("plusInt8# both literals refuses",document "plusInt8#" [lit "1",lit "2"]),
   ("negative zero refuses",document "plusInt8#" [var formalId,lit "-0"]),
   ("plus sign refuses",document "plusInt8#" [var formalId,lit "+1"]),
   ("leading zero refuses",document "plusInt8#" [var formalId,lit "01"]),
   ("below range refuses",document "plusInt8#" [var formalId,lit "-129"]),
   ("above range refuses",document "plusInt8#" [var formalId,lit "128"]),
   ("wrong formal/result rep refuses",documentRep "int" "plusInt8#" [var formalId,lit "1"]),
   ("extra formal field refuses",JObj [("bindings",JArr [entryWithFormal
      (JObj [("id",formalId),("reps",JArr [JStr "int8"]),("exported",JBool True)])
      "int8" "plusInt8#" [var formalId,lit "1"])])]



main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let allChecks = positiveChecks ++ [(name,refused (project doc)) | (name,doc)<-negativeDocs]
      disjoint = [ ("binary Int8 var-var lane refuses literal",refused
        (Binary.projectInt8ArithmeticPlan wanted method docHash sourceHash base)) ]
      checks = allChecks ++ disjoint
      failures = [name | (name,ok)<-checks,not ok]
  mapM_ (\(name,ok) -> if ok then putStrLn ("PASS "++name) else hPutStrLn stderr ("FAIL "++name)) checks
  if null failures then putStrLn ("SizedIntArithmeticLiteralCheck: "++show (length checks)++" checks passed") else exitFailure
