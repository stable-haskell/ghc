-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Focused source-projector/model checks only; not a capture or native oracle.
module Main (main) where

import Control.Monad (unless)
import CharChr (projectChrPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawChr" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

formalID, globalID :: JVal
formalID = local "value" "0"
globalID = JObj
  [("entity", JStr "binding"), ("module", JStr "Main"), ("name", JStr "rawChr"),
   ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

arg :: JVal -> String -> JVal
arg ident repName = JObj [("id", ident), ("reps", JArr [JStr repName])]

entry :: String -> JVal -> String -> String -> JVal
entry operation operand formalRep resultRep = JObj
  [("binder", JObj [("exported", JBool True), ("id", globalID),
                    ("reps", JArr [JStr "lifted"])]),
   ("rhs", JObj
     [("args", JArr [arg formalID formalRep]),
      ("body", JObj [("args", JArr [operand]), ("e", JStr "op"),
          ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
          ("result_reps", JArr [JStr resultRep])]),
      ("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
      ("type_reps", JArr [JStr resultRep]), ("update", JStr "reentrant")])]

document :: JVal -> JVal
document worker = JObj [("bindings", JArr [worker])]

documentMany :: [JVal] -> JVal
documentMany workers = JObj [("bindings", JArr workers)]

setField :: String -> JVal -> JVal -> JVal
setField name replacement (JObj fields) = JObj
  [(key, if key == name then replacement else value) | (key, value) <- fields]
setField _ _ value = value

putField :: String -> JVal -> JVal -> JVal
putField name replacement (JObj fields) = JObj
  ((name, replacement) : filter ((/= name) . fst) fields)
putField _ _ value = value

mapFirstBinding :: (JVal -> JVal) -> JVal -> JVal
mapFirstBinding change (JObj fields) = JObj
  [(key, if key == "bindings" then mapArray value else value) | (key, value) <- fields]
  where
    mapArray (JArr (first : rest)) = JArr (change first : rest)
    mapArray value = value
mapFirstBinding _ value = value

setRhsField :: String -> JVal -> JVal -> JVal
setRhsField name replacement = mapFirstBinding $ \binding -> case binding of
  JObj fields -> JObj
    [(key, if key == "rhs" then putField name replacement value else value)
    | (key, value) <- fields]
  value -> value

removeRhsField :: String -> JVal -> JVal
removeRhsField name = mapFirstBinding $ \binding -> case binding of
  JObj fields -> JObj
    [(key, if key == "rhs" then removeField name value else value) | (key, value) <- fields]
  value -> value
  where
    removeField fieldName (JObj fields) = JObj
      [(key, fieldValue) | (key, fieldValue) <- fields, key /= fieldName]
    removeField _ value = value

setBodyField :: String -> JVal -> JVal -> JVal
setBodyField name replacement = mapFirstBinding $ \binding -> case binding of
  JObj fields -> JObj
    [(key, if key == "rhs" then setRhs value else value) | (key, value) <- fields]
  value -> value
  where
    setRhs (JObj rhs) = JObj
      [(rhsKey, if rhsKey == "body" then setField name replacement body else body)
      | (rhsKey, body) <- rhs]
    setRhs value = value

base :: JVal
base = document (entry "chr#" (var formalID) "int" "word")

project :: WantedWorker -> MethodSpec -> JVal -> Either String Plan
project worker spec doc = projectChrPlan worker spec docHash sourceHash doc

expectedCode :: [Op]
expectedCode =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
  ]

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted doc predicate = case project wanted method doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

refused :: Either String a -> Bool
refused (Left message) = not (null message)
refused (Right _) = False

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right decoded -> decoded == plan && validatePlan decoded == Right ()

-- A small interpreter for this one existing copy sequence. It is a plan
-- model, not a substitute for the pinned FIRST/native/JAR execution.
modelResult :: Plan -> Integer -> Either String Integer
modelResult plan input = case pCode plan of
  [OLabel "entry" initialized, OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2,
   OLLoad 2, OLStore 4,
   OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
    | initialized == [0, 1] -> Right (signed64 input)
  _ -> Left "unexpected chr# identity-copy plan"

mask64 :: Integer
mask64 = 18446744073709551615

signed64 :: Integer -> Integer
signed64 value =
  let bits = value `mod` (mask64 + 1)
  in if bits >= 9223372036854775808 then bits - (mask64 + 1) else bits

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("direct chr# identity plan", accepted base (\plan ->
        pCode plan == expectedCode && length (pCode plan) == 15 && roundTrip plan))
  , ("fixed banks, owner, slots and admission", accepted base (\plan ->
        pWorker plan == WorkerIdent "main" "Main" "rawChr" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        && pReserved plan == exactReserved
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
  , ("valid-range chr#/ord# round trips", accepted base (\plan ->
        all (\value -> modelResult plan value == Right value) validValues))
  , ("implementation-only raw identity controls", accepted base (\plan ->
        all (\value -> modelResult plan value == Right (signed64 value)) rawControls))
  , ("current nonprofiling cost-centre envelope", accepted
        (setRhsField "ccs" (JStr "current") base) (const True))
  ]
  where
    validValues = [0, 1, 65, 127, 128, 0xD7FF, 0xD800, 0xDFFF,
                   0xE000, 0xFFFF, 0x10000, 0x1F600, 0x10FFFF]
    rawControls = [-1, 0x110000, negate (2 ^ (63 :: Int)), 2 ^ (63 :: Int) - 1]

negativeChecks :: [(String, Bool)]
negativeChecks =
  [ ("wrong primitive", refused (project wanted method
        (document (entry "ord#" (var formalID) "int" "word"))))
  , ("wrong formal representation", refused (project wanted method
        (document (entry "chr#" (var formalID) "word" "word"))))
  , ("wrong closure result representation", changedRefused
        (setRhsField "type_reps" (JArr [JStr "int"]) base))
  , ("wrong op result representation", changedRefused
        (setBodyField "result_reps" (JArr [JStr "int"]) base))
  , ("case body", changedRefused (setBodyField "e" (JStr "case") base))
  , ("dead-end closure", changedRefused (setRhsField "dead_end" (JBool True) base))
  , ("literal operand", refused (project wanted method
        (document (entry "chr#" (JObj [("lit", JObj [])]) "int" "word"))))
  , ("wrong exact formal identity", refused (project wanted method
        (document (entry "chr#" (var (local "other" "1")) "int" "word"))))
  , ("same-name different-ordinal operand", refused (project wanted method
        (document (entry "chr#" (var (local "value" "1")) "int" "word"))))
  , ("duplicate selected worker", refused (project wanted method
        (documentMany [entry "chr#" (var formalID) "int" "word",
                       entry "chr#" (var formalID) "int" "word"])))
  , ("captured worker", changedRefused
        (document (addFree (entry "chr#" (var formalID) "int" "word"))))
  , ("wrong namespace", refused (project (wanted { wwNs = "c" }) method base))
  , ("nonzero X bank", refused (project wanted (method { msBankX = 1 }) base))
  , ("nondefault Y bank", refused (project wanted (method { msBankY = 2 }) base))
  , ("wrong owner", refused (project wanted (method { msOwner = "hs/other/Main" }) base))
  , ("noncanonical method", refused (project wanted (method { msName = "b07" }) base))
  , ("missing cost-centre field", refused (project wanted method (removeRhsField "ccs" base)))
  , ("profiling cost centre", refused (project wanted method
        (setRhsField "ccs" (JStr "named:profile") base)))
  ]
  where
    changedRefused mutant = mutant /= base && refused (project wanted method mutant)
    addFree (JObj fields) = JObj
      [(key, if key == "rhs" then addRhs value else value) | (key, value) <- fields]
    addFree value = value
    addRhs (JObj fields) = JObj
      [(key, if key == "free" then JArr [formalID] else value) | (key, value) <- fields]
    addRhs value = value

main :: IO ()
main = do
  let checks = positiveChecks ++ negativeChecks
      failures = [name | (name, passed) <- checks, not passed]
  unless (null failures) $ do
    mapM_ (hPutStrLn stderr . ("CharChrCheck: " ++)) failures
    exitFailure
  putStrLn ("ALL " ++ show (length checks) ++ " CHAR CHR CHECKS PASSED")
