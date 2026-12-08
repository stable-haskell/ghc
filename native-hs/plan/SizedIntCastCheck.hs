-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded pure checks for the sized Int cast projector. Synthetic JSTG
-- values and the physical interpreter are not frontend/JVM qualification.
-- Strict build target is pinned GHC -Wall -Werror with existing -i paths;
-- compilation and all native/JAR runs remain UNRUN under the resource hold.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Int (Int64)
import Data.List (nub)
import Data.Word (Word64)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (WantedWorker (..))
import PlanModel
import SizedIntCast (projectSizedIntCastPlan)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

data Conversion = C8ToInt | C16ToInt | C32ToInt
  | CIntTo8 | CIntTo16 | CIntTo32
  deriving (Eq, Show)

conversions :: [Conversion]
conversions = [C8ToInt, C16ToInt, C32ToInt, CIntTo8, CIntTo16, CIntTo32]

operationName, inputRep, outputRep, workerName :: Conversion -> String
operationName C8ToInt = "int8ToInt#"
operationName C16ToInt = "int16ToInt#"
operationName C32ToInt = "int32ToInt#"
operationName CIntTo8 = "intToInt8#"
operationName CIntTo16 = "intToInt16#"
operationName CIntTo32 = "intToInt32#"
inputRep C8ToInt = "int8"
inputRep C16ToInt = "int16"
inputRep C32ToInt = "int32"
inputRep CIntTo8 = "int"
inputRep CIntTo16 = "int"
inputRep CIntTo32 = "int"
outputRep C8ToInt = "int"
outputRep C16ToInt = "int"
outputRep C32ToInt = "int"
outputRep CIntTo8 = "int8"
outputRep CIntTo16 = "int16"
outputRep CIntTo32 = "int32"
workerName conversion = "raw" ++ operationName conversion

shiftCount :: Conversion -> Integer
shiftCount C8ToInt = 56
shiftCount C16ToInt = 48
shiftCount C32ToInt = 32
shiftCount CIntTo8 = 56
shiftCount CIntTo16 = 48
shiftCount CIntTo32 = 32

width :: Conversion -> Int
width C8ToInt = 8
width C16ToInt = 16
width C32ToInt = 32
width CIntTo8 = 8
width CIntTo16 = 16
width CIntTo32 = 32

wanted :: Conversion -> WantedWorker
wanted conversion = WantedWorker "main" "Main" (workerName conversion) "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "value"),
  ("ns", JStr "v"), ("ord", JNum "0")]

global, formal, operation, entry, base :: Conversion -> JVal
global conversion = JObj
  [("entity", JStr "binding"), ("module", JStr "Main"),
   ("name", JStr (workerName conversion)), ("ns", JStr "v"), ("unit", JStr "main")]
formal conversion = JObj [("id", local), ("reps", JArr [JStr (inputRep conversion)])]
operation conversion = JObj
  [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
   ("op", JObj [("k", JStr "primop"), ("name", JStr (operationName conversion))]),
   ("result_reps", JArr [JStr (outputRep conversion)])]
entry conversion = JObj
  [("binder", JObj [("exported", JBool True), ("id", global conversion),
                    ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
       ("ccs", JStr "dont-care"), ("free", JArr []),
       ("args", JArr [formal conversion]), ("body", operation conversion),
       ("type_reps", JArr [JStr (outputRep conversion)])])]
base conversion = JObj [("bindings", JArr [entry conversion])]

data Step = Key String | Index Int

alter :: [Step] -> (JVal -> JVal) -> JVal -> JVal
alter [] change value = change value
alter (Key name : rest) change (JObj fields) = JObj
  [(key, if key == name then alter rest change value else value) | (key, value) <- fields]
alter (Index index : rest) change (JArr values) = JArr
  [if position == index then alter rest change value else value
    | (position, value) <- zip [0 ..] values]
alter _ _ value = value

put :: String -> JVal -> JVal -> JVal
put name value (JObj fields) = JObj ((name, value) : filter ((/= name) . fst) fields)
put _ _ value = value

dropKey :: String -> JVal -> JVal
dropKey name (JObj fields) = JObj (filter ((/= name) . fst) fields)
dropKey _ value = value

duplicate :: String -> JVal -> JVal -> JVal
duplicate name value (JObj fields) = JObj ((name, value) : fields)
duplicate _ _ value = value

bindingPath, rhsPath, bodyPath, formalPath, operandPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalPath = rhsPath ++ [Key "args", Index 0]
operandPath = bodyPath ++ [Key "args", Index 0]

project :: Conversion -> JVal -> Either String Plan
project conversion = projectSizedIntCastPlan (wanted conversion) method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: Conversion -> JVal -> (Plan -> Bool) -> Bool
accepted conversion doc predicate = case project conversion doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right decoded -> decoded == plan && validatePlan decoded == Right ()

expectedCode :: Conversion -> [Op]
expectedCode conversion =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLdcInt (shiftCount conversion), OLShl,
  OLdcInt (shiftCount conversion), OLShr, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: Conversion -> [(String, Bool)]
positiveChecks conversion =
  [ ("closed op table and exact 19-op signed plan", accepts original (\plan ->
      pCode plan == expectedCode conversion && length (pCode plan) == 19))
  , ("canonical bank-zero ABI and v1.2 admission", accepts original (\plan ->
      pWorker plan == WorkerIdent "main" "Main" (workerName conversion) "v"
        && pMethod plan == method && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV12
        && pReserved plan == exactReserved
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]))
  , ("encode decode and validate", accepts original roundTrip)
  , ("JSON object key order does not change selection", accepts (reverseObjects original) roundTrip)
  , ("v1.2 signed shifts are adjacent to the long value", accepts original (\plan ->
      let code = pCode plan
      in case dropWhile (/= OLLoad 2) code of
        (_ : OLdcInt left : OLShl : OLdcInt right : OLShr : OLStore 4 : _) ->
          left == shiftCount conversion && right == shiftCount conversion
        _ -> False))
  ]
  where
    original = base conversion
    accepts = accepted conversion
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

data StackValue = Fiber | WordBank | Small Integer | Wide Word64
  deriving (Eq, Show)
data Machine = Machine [StackValue] [(Int, Word64)] [(Integer, Word64)] Bool

sentinel :: Word64
sentinel = 0x76543210fedcba98

execute :: Plan -> Word64 -> Either String (Word64, Word64)
execute plan input = do
  Machine stack _ bank returned <- runMachine (pCode plan)
  case (stack, lookup 0 bank, lookup 1 bank, returned) of
    ([], Just result, Just untouched, True) -> Right (result, untouched)
    _ -> Left "incomplete physical return"
  where
    -- Total: explicit strict recursion over the plan operations (no lazy 'foldl').
    runMachine = go (Right (Machine [] [] [(0, input), (1, sentinel)] False))
      where
        go acc [] = acc
        go acc (instruction : rest) =
          let acc' = step acc instruction
          in acc' `seq` go acc' rest
    step (Left why) _ = Left why
    step (Right (Machine stack slots bank False)) instruction = case (instruction, stack) of
      (OLabel "entry" [0, 1], []) -> Right (Machine stack slots bank False)
      (OALoad 1, _) -> Right (Machine (Fiber : stack) slots bank False)
      (OGetField, Fiber : rest) -> Right (Machine (WordBank : rest) slots bank False)
      (OLdcInt number, _) -> Right (Machine (Small number : stack) slots bank False)
      (OLALoad, Small index : WordBank : rest) -> case lookup index bank of
        Just value -> Right (Machine (Wide value : rest) slots bank False)
        Nothing -> Left "word bank read outside initialized entries"
      (OLStore slot, Wide value : rest) ->
        Right (Machine rest ((slot, value) : filter ((/= slot) . fst) slots) bank False)
      (OLLoad slot, _) -> case lookup slot slots of
        Just value -> Right (Machine (Wide value : stack) slots bank False)
        Nothing -> Left "uninitialized long local"
      (OLShl, Small count : Wide value : rest) ->
        Right (Machine (Wide (value `shiftL` fromInteger count) : rest) slots bank False)
      (OLShr, Small count : Wide value : rest) ->
        let signed = fromIntegral value :: Int64
        in Right (Machine (Wide (fromIntegral (signed `shiftR` fromInteger count)) : rest)
             slots bank False)
      (OLAStore, Wide value : Small index : WordBank : rest) -> case lookup index bank of
        Just _ -> Right (Machine rest slots ((index, value) : filter ((/= index) . fst) bank) False)
        Nothing -> Left "word bank write outside initialized entries"
      (OIReturn, [Small 2]) -> Right (Machine [] slots bank True)
      _ -> Left ("unexpected physical traffic: " ++ show instruction ++ " " ++ show stack)
    step _ _ = Left "instruction after return"

referenceResult :: Conversion -> Word64 -> Word64
referenceResult conversion input = fromInteger signed
  where
    modulus = 2 ^ width conversion
    low = toInteger input `mod` modulus
    signBit = modulus `div` 2
    signed = if low >= signBit then low - modulus else low

edgeInputs :: Conversion -> [Word64]
edgeInputs conversion = nub
  [0, 1, negativeOne, minSigned, maxSigned, belowMin, aboveMax,
       0x0123456789abcdef, 0x8000000000000000, maxBound]
  where
    modulus = 2 ^ width conversion :: Integer
    minSigned = fromInteger (negate (modulus `div` 2))
    maxSigned = fromInteger (modulus `div` 2 - 1)
    belowMin = minSigned - 1
    aboveMax = maxSigned + 1
    negativeOne = maxBound

modelChecks :: Conversion -> [(String, Bool)]
modelChecks conversion = case project conversion (base conversion) of
  Left _ -> [("physical edge model has source plan", False)]
  Right plan ->
    [("bounded edge result " ++ show input, case execute plan input of
        Right (output, untouched) -> output == referenceResult conversion input
          && untouched == sentinel
        Left _ -> False)
      | input <- edgeInputs conversion]

negativeDocuments :: Conversion -> [(String, JVal)]
negativeDocuments conversion =
  [ ("non-object document", JNull)
  , ("missing worker", JObj [("bindings", JArr [])])
  , ("ambiguous exact top worker", JObj [("bindings", JArr [entry conversion, entry conversion])])
  , ("duplicate document key", duplicate "bindings" (JArr []) original)
  , ("duplicate binder id key", alter (bindingPath ++ [Key "binder", Key "id"])
      (duplicate "name" (JStr (workerName conversion))) original)
  , ("duplicate rhs key", alter bindingPath (duplicate "rhs" (JObj [])) original)
  , ("duplicate formal rep key", alter formalPath (duplicate "reps" (JArr [])) original)
  , ("duplicate operation key", alter (bodyPath ++ [Key "op"])
      (duplicate "name" (JStr (operationName conversion))) original)
  , ("capture", alter rhsPath (put "free" (JArr [local])) original)
  , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) original)
  , ("non-reentrant rhs", alter rhsPath (put "update" (JStr "updatable")) original)
  , ("non-op body", alter bodyPath (put "e" (JStr "case")) original)
  , ("missing unary formal", alter rhsPath (put "args" (JArr [])) original)
  , ("two formals", alter rhsPath (put "args" (JArr [formal conversion, formal conversion])) original)
  , ("missing operand", alter bodyPath (put "args" (JArr [])) original)
  , ("two operands", alter bodyPath (put "args" (JArr [JObj [("var", local)], JObj [("var", local)]])) original)
  , ("literal operand", alter operandPath (const (JObj [("lit", JObj [])])) original)
  , ("operand extra key", alter operandPath (put "extra" (JBool True)) original)
  , ("ghost operand ordinal", alter (operandPath ++ [Key "var"]) (put "ord" (JNum "1")) original)
  , ("ghost operand name", alter (operandPath ++ [Key "var"]) (put "name" (JStr "ghost")) original)
  , ("forbidden parent identity field", alter (operandPath ++ [Key "var"])
      (put "parent" (JStr "Main")) original)
  , ("partial formal qualification", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main")) original)
  , ("formal lacks ordinal", alter (formalPath ++ [Key "id"]) (dropKey "ord") original)
  , ("top-level wrong namespace", alter (bindingPath ++ [Key "binder", Key "id"])
      (put "ns" (JStr "d")) original)
  , ("wrong operation kind", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) original)
  , ("wrong source operation", case otherOperation conversion of
      Just other -> alter (bodyPath ++ [Key "op"])
        (put "name" (JStr other)) original
      Nothing -> original)
  , ("operation extra key", alter (bodyPath ++ [Key "op"])
      (put "selector" (JStr "int8")) original)
  , ("closure result rep mismatch", alter rhsPath (put "type_reps" (JArr [JStr (inputRep conversion)])) original)
  , ("operation result rep mismatch", alter bodyPath (put "result_reps" (JArr [JStr (inputRep conversion)])) original)
  , ("wrong formal rep", alter formalPath
      (put "reps" (JArr [JStr (if inputRep conversion == "int" then "int8" else "int")])) original)
  ]
  where
    original = base conversion

otherOperation :: Conversion -> Maybe String
otherOperation conversion = case filter (/= operationName conversion)
  [operationName candidate | candidate <- conversions] of
    (other : _) -> Just other
    [] -> Nothing

negativeChecks :: Conversion -> [(String, Bool)]
negativeChecks conversion =
  [("refuse " ++ name, refused (project conversion document))
    | (name, document) <- negativeDocuments conversion]
  ++ [("bad method " ++ name, refused (projectSizedIntCastPlan (wanted conversion)
        (method {mName = name}) docHash sourceHash (base conversion)))
      | name <- ["", "b", "b-1", "bword", "b2147483648"]]
  ++ [("bad " ++ label ++ " hash", refused
        (projectSizedIntCastPlan (wanted conversion) method badDoc badSource (base conversion)))
      | (label, badDoc, badSource) <-
          [("doc", "bad", sourceHash), ("source", docHash, replicate 63 'a')]]
  ++ [("wrong signed shift fails exact plan check " ++ show badShift,
        case project conversion (base conversion) of
          Right plan -> pCode plan /= map (\op -> if op == OLdcInt (shiftCount conversion)
            then OLdcInt badShift else op) (pCode plan)
          Left _ -> False)
      | badShift <- [shiftCount conversion + 1]]

parameterChecks :: Conversion -> [(String, Bool)]
parameterChecks conversion =
  [ ("empty wanted worker", refused (projectSizedIntCastPlan
      ((wanted conversion) {wwName = ""}) method docHash sourceHash (base conversion)))
  , ("wrong wanted unit", refused (projectSizedIntCastPlan
      ((wanted conversion) {wwUnit = "other"}) method docHash sourceHash (base conversion)))
  , ("uppercase hex hashes remain valid", case projectSizedIntCastPlan (wanted conversion)
      method (replicate 64 'A') (replicate 64 'B') (base conversion) of
        Right plan -> validatePlan plan == Right ()
        Left _ -> False)
  ]

main :: IO ()
main = do
  let checks = [(show conversion ++ ": " ++ name, passed)
        | conversion <- conversions
        , (name, passed) <- positiveChecks conversion ++ modelChecks conversion
            ++ negativeChecks conversion ++ parameterChecks conversion]
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("SizedIntCastCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
