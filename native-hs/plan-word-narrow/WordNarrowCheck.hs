-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused unary jvm64 Word# narrow-to-width admission and physical checks.
-- Synthetic documents below are unit models, not frontend captures or native
-- oracles. Full document validation and established source/document hashes
-- belong to the caller. Fresh original-op fixture capture and native/JAR
-- remain owed.
-- Strict build: pinned GHC -Wall -Werror, base only, existing project -i paths.
module Main (main) where

import Control.Monad (foldM)
import Data.Bits (shiftL, shiftR)
import Data.List (nub)
import Data.Word (Word64)
import EqualProject (projectEqualWorker)
import IntArithmetic (projectArithmeticPlan)
import IntChain (projectChainPlan)
import IntChainThree (projectChainThreePlan)
import IntNegate (projectNegatePlan)
import IntOrderCase (projectNeqCasePlan, projectOrderCasePlan)
import IntPredicate (projectPredicatePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WordCast (projectInt2WordPlan, projectWord2IntPlan)
import WordComplement (projectWordComplementPlan)
import WordLiteral (projectWordLiteralPlan)
import WordNarrow (projectNarrow16WordPlan, projectNarrow32WordPlan, projectNarrow8WordPlan)
import WordProject (projectWordPlan)
import WordShiftLiteral (projectWordShiftLiteralPlan)

data Width = N8 | N16 | N32 deriving (Eq, Show)

widths :: [Width]
widths = [N8, N16, N32]

operationName, workerName :: Width -> String
operationName N8 = "narrow8Word#"
operationName N16 = "narrow16Word#"
operationName N32 = "narrow32Word#"
workerName N8 = "rawNarrow8Word"
workerName N16 = "rawNarrow16Word"
workerName N32 = "rawNarrow32Word"

-- Per-width constant shift: (x << K) then logical >>> K keeps the low N bits.
shiftCount :: Width -> Integer
shiftCount N8 = 56
shiftCount N16 = 48
shiftCount N32 = 32

bitWidth :: Width -> Int
bitWidth N8 = 8
bitWidth N16 = 16
bitWidth N32 = 32

wanted :: Width -> WantedWorker
wanted width = WantedWorker "main" "Main" (workerName width) "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
  ("ns", JStr "v"), ("ord", JNum "0")]

global, argument, operation, entry, base :: Width -> JVal
global width = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr (workerName width)), ("ns", JStr "v"), ("unit", JStr "main")]
argument _ = JObj [("id", local), ("reps", JArr [JStr "word"])]
operation width = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
  ("op", JObj [("k", JStr "primop"), ("name", JStr (operationName width))]),
  ("result_reps", JArr [JStr "word"])]
entry width = JObj
  [("binder", JObj [("exported", JBool True), ("id", global width), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
      ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument width]),
      ("body", operation width), ("type_reps", JArr [JStr "word"])])]
base width = JObj [("bindings", JArr [entry width])]

data Step = Key String | Index Int

-- A wrong path leaves the positive model unchanged, so the negative fails.
alter :: [Step] -> (JVal -> JVal) -> JVal -> JVal
alter [] change value = change value
alter (Key name : rest) change (JObj fields) = JObj
  [(key, if key == name then alter rest change value else value) | (key, value) <- fields]
alter (Index index : rest) change (JArr values) = JArr
  [if i == index then alter rest change value else value | (i, value) <- zip [0 ..] values]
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

projectWith :: Width -> WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectWith N8 = projectNarrow8WordPlan
projectWith N16 = projectNarrow16WordPlan
projectWith N32 = projectNarrow32WordPlan

project :: Width -> JVal -> Either String Plan
project width = projectWith width (wanted width) method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: Width -> JVal -> (Plan -> Bool) -> Bool
accepted width doc predicate = case project width doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

expectedCode :: Width -> [Op]
expectedCode width =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLdcInt shift, OLShl, OLdcInt shift, OLUShr, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
  where shift = shiftCount width

positiveChecks :: Width -> [(String, Bool)]
positiveChecks width =
  [ ("exact 19-op two-shift narrow, no conversion", accepts original (\plan ->
      pCode plan == expectedCode width && length (pCode plan) == 19))
  , ("physical slots and reserved ABI", accepts original (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved plan == exactReserved))
  , ("source document target and v1.2 admission bindings", accepts original (\plan ->
      pDocHash plan == docHash && pSrcHash plan == sourceHash && pMethod plan == method
        && pWorker plan == WorkerIdent "main" "Main" (workerName width) "v"
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV12))
  , ("encode decode validate", accepts original roundTrip)
  , ("key order irrelevant", accepts (reverseObjects original) roundTrip)
  , ("nonrecursive top bind group", accepts (group False) roundTrip)
  , ("recursive top bind group", accepts (group True) roundTrip)
  , ("consistent renamed local", accepts (changeLocal "name" (JStr "renamed")) roundTrip)
  , ("largest local ordinal", accepts (changeLocal "ord" (JNum "2147483647")) roundTrip)
  , ("global ordinal retained for selection", accepts
      (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) original) roundTrip)
  ]
  where
    original = base width
    accepts = accepted width
    group recursive = JObj [("bindings", JArr [JObj [("kind", JStr "bind"),
      ("rec", JBool recursive), ("binds", JArr [entry width])]])]
    changeLocal key value = alter (formalPath ++ [Key "id"]) (put key value)
      (alter (operandPath ++ [Key "var"]) (put key value) original)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- An independent interpreter of the exact physical traffic: LONG narrow via
-- one left shift and one LOGICAL right shift with the per-width constant.
-- Bank1's sentinel must survive, and IRETURN must consume explicit RETURN2.
data StackValue = Fiber | WordBank | Small Integer | Wide Word64
  deriving (Eq, Show)
data Machine = Machine [StackValue] [(Int, Word64)] [(Integer, Word64)] Bool

sentinel :: Word64
sentinel = 0x76543210fedcba98

execute :: Plan -> Word64 -> Either String (Word64, Word64)
execute plan bits = do
  Machine stack _ bank returned <- foldM step (Machine [] [] [(0, bits), (1, sentinel)] False) (pCode plan)
  case (stack, lookup 0 bank, lookup 1 bank, returned) of
    ([], Just result, Just untouched, True) -> Right (result, untouched)
    _ -> Left "incomplete physical return"
  where
    step (Machine stack slots bank False) instruction = case (instruction, stack) of
      (OLabel "entry" [0, 1], []) -> Right (Machine stack slots bank False)
      (OALoad 1, _) -> Right (Machine (Fiber : stack) slots bank False)
      (OGetField, Fiber : rest) -> Right (Machine (WordBank : rest) slots bank False)
      (OLdcInt number, _) -> Right (Machine (Small number : stack) slots bank False)
      (OLALoad, Small index : WordBank : rest) -> case lookup index bank of
        Just value -> Right (Machine (Wide value : rest) slots bank False)
        Nothing -> Left "bank read out of range"
      (OLStore slot, Wide value : rest) ->
        Right (Machine rest ((slot, value) : filter ((/= slot) . fst) slots) bank False)
      (OLLoad slot, _) -> case lookup slot slots of
        Just value -> Right (Machine (Wide value : stack) slots bank False)
        Nothing -> Left "uninitialized physical slot"
      (OLShl, Small count : Wide value : rest) ->
        Right (Machine (Wide (value `shiftL` fromIntegral count) : rest) slots bank False)
      (OLUShr, Small count : Wide value : rest) ->
        Right (Machine (Wide (value `shiftR` fromIntegral count) : rest) slots bank False)
      (OLAStore, Wide value : Small index : WordBank : rest) -> case lookup index bank of
        Just _ -> Right (Machine rest slots ((index, value) : filter ((/= index) . fst) bank) False)
        Nothing -> Left "bank write out of range"
      (OIReturn, [Small 2]) -> Right (Machine [] slots bank True)
      _ -> Left ("unexpected physical traffic: " ++ show instruction ++ " " ++ show stack)
    step _ _ = Left "instruction after return"

-- High-bit/zero-fill boundaries: mask edges, the top bit alone and around it,
-- all-ones/all-but-one, representative patterns, and every single-bit case.
bitInputs :: Width -> [Word64]
bitInputs width = nub ([0, 1, mask - 1, mask, mask + 1, highBit - 1, highBit, highBit + 1,
  maxBound - 1, maxBound, 0x0123456789abcdef, 0xfedcba9876543210, 0xff00000000000000]
  ++ concat [[(2 ^ bit), (2 ^ bit) - 1] | bit <- [0 .. 63 :: Int]])
  where
    mask = (2 ^ bitWidth width) :: Word64
    highBit = (2 ^ (63 :: Int)) :: Word64

-- Reference semantics keep the low N bits: unbounded modulo, so host-word
-- interpretation cannot smuggle in sign extension.
referenceResult :: Width -> Word64 -> Integer
referenceResult width bits = toInteger bits `mod` (2 ^ bitWidth width)

observes :: Width -> Word64 -> Word64 -> Plan -> Bool
observes width bits expected plan =
  case execute plan bits of
    Right (result, untouched) -> result == expected && untouched == sentinel
      && toInteger result == referenceResult width bits
    Left _ -> False

modelChecks :: Width -> [(String, Bool)]
modelChecks width =
  [("high bit clears on narrow (zero-fill, not sign-extend)",
    accepted width (base width) (observes width (2 ^ (63 :: Int)) 0))
  ,("all-ones narrow to the width mask",
    accepted width (base width) (observes width maxBound ((2 ^ bitWidth width) - 1)))
  ]
  ++ [("bank bits and interpretation " ++ show bits, accepted width (base width) (\plan ->
    case execute plan bits of
      Right (result, untouched) -> toInteger result == referenceResult width bits
        && untouched == sentinel
      Left _ -> False)) | bits <- bitInputs width]

negativeDocuments :: Width -> [(String, JVal)]
negativeDocuments width =
  [ ("nonobject", JNull)
  , ("missing worker", JObj [("bindings", JArr [])])
  , ("nonarray bindings", JObj [("bindings", selected)])
  , ("nested is not top", JObj [("bindings", JArr [JObj [("body", selected)]])])
  , ("ambiguous exact worker", JObj [("bindings", JArr [selected, selected])])
  , ("ambiguous ordinal workers", JObj [("bindings", JArr [selected,
      alter [Key "binder", Key "id"] (put "ord" (JNum "1")) selected])])
  , ("duplicate document key", duplicate "bindings" (JArr []) original)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) original)
  , ("duplicate formal id", alter formalPath (duplicate "id" local) original)
  , ("duplicate operand identity key", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) original)
  , ("qualified formal", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) original)
  , ("nonordinal formal", alter (formalPath ++ [Key "id"]) (dropKey "ord") original)
  , ("no formal", alter rhsPath (put "args" (JArr [])) original)
  , ("dummy second formal", alter rhsPath (put "args" (JArr [argument width, argument width])) original)
  , ("capture", alter rhsPath (put "free" (JArr [local])) original)
  , ("constructor rhs", alter rhsPath (put "kind" (JStr "con")) original)
  , ("no input rep", alter formalPath (put "reps" (JArr [])) original)
  , ("multiple input reps", alter formalPath (put "reps" (JArr [JStr "word", JStr "word"])) original)
  , ("no output rep", alter rhsPath (put "type_reps" (JArr [])) original)
  , ("multiple result reps", alter bodyPath (put "result_reps" (JArr [JStr "word", JStr "word"])) original)
  , ("no operand", alter bodyPath (put "args" (JArr [])) original)
  , ("two operands", alter bodyPath (put "args" (JArr [JObj [("var", local)], JObj [("var", local)]])) original)
  , ("literal operand", alter operandPath (const literal) original)
  , ("literal plus variable", alter operandPath (put "lit" literal) original)
  , ("operand extra key", alter operandPath (put "extra" (JBool True)) original)
  , ("operand lacks ordinal", alter (operandPath ++ [Key "var"]) (dropKey "ord") original)
  , ("duplicate operation name", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr (operationName width))) original)
  , ("foreign operation", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) original)
  , ("unlifted top binder", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word"])) original)
  ]
  ++ [("missing rhs " ++ key, alter rhsPath (dropKey key) original)
      | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
  ++ [("missing body " ++ key, alter bodyPath (dropKey key) original)
      | key <- ["e", "op", "args", "result_reps"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) original)
      | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
  ++ [("wrong formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) original)
      | rep <- ["lifted", "int", "word", "word64", "int64", "int8", "word8", "addr", "void"],
        rep /= "word"]
  ++ [("wrong rhs result " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) original)
      | rep <- ["lifted", "int", "word64", "int64", "void"]]
  ++ [("wrong op result " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) original)
      | rep <- ["lifted", "int", "word64", "int64", "void"]]
  ++ [("body shape " ++ tag, alter bodyPath (put "e" (JStr tag)) original)
      | tag <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
  ++ [("wrong original operation " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) original)
      | name <- filter (/= operationName width)
          ["narrow8Word#", "narrow16Word#", "narrow32Word#", "narrow8Int#", "narrow16Int#", "narrow32Int#",
           "word2Int#", "int2Word#", "uncheckedShiftL#", "uncheckedShiftRL#", "+#", "plusWord#", "not#", "chr#"]]
  ++ [("operand full identity " ++ key, alter (operandPath ++ [Key "var"]) (put key value) original)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("ord", JNum "1"), ("parent", JStr "x")]]
  ++ [("formal identity " ++ key, alter (formalPath ++ [Key "id"]) (put key value) original)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("parent", JStr "x")]]
  ++ [("top identity " ++ key, alter (bindingPath ++ [Key "binder", Key "id"]) (put key (JStr "other")) original)
      | key <- ["entity", "module", "name", "ns", "unit"]]
  ++ [("malformed ordinal " ++ show value, alter (formalPath ++ [Key "id"]) (put "ord" value) original)
      | value <- [JStr "0", JNum "-1", JNum "01", JNum "2147483648", JNum "1.0", JNum "", JNum "\x0661"]]
  where
    original = base width
    selected = entry width
    literal = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "word"), ("value", JStr "0")])]

parameterChecks :: Width -> [(String, Bool)]
parameterChecks width =
  [("bad method name " ++ show name, refused (call (wanted width) (method {mName = name}) docHash sourceHash))
      | name <- ["", "b", "b-1", "bnotdigits", "b\x0661", "b1\n"]]
  ++ [("bad owner", refused (call (wanted width) (method {mOwner = "java/lang/Object"}) docHash sourceHash))
     ,("empty worker", refused (call ((wanted width) {wwName = ""}) method docHash sourceHash))
     ,("wrong namespace", refused (call ((wanted width) {wwNs = "d"}) method docHash sourceHash))
     ,("bad source hash", refused (call (wanted width) method docHash "bad"))]
  ++ [("bad document hash " ++ show digest, refused (call (wanted width) method digest sourceHash))
      | digest <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  where
    call want target digest source = projectWith width want target digest source (base width)

layoutChecks :: Width -> [(String, Bool)]
layoutChecks width = case project width (base width) of
  Left _ -> [("layout prerequisite", False)]
  Right plan ->
    [ ("overlap refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    , ("split long refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
    , ("upper half refuses", refused (validatePlan (plan {pCode = map (\instruction ->
        if instruction == OLLoad 2 then OLLoad 3 else instruction) (pCode plan)})))
    , ("uninitialized input refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 2) (pCode plan)})))
    , ("uninitialized result refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    , ("wrong slot type refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyInt, SlotDecl 4 2 TyLong]})))
    ]

-- Call each old projector directly: a future parent route gains these new
-- lanes, so routeWorker is deliberately not a cross-lane refusal oracle.
-- The sibling widths refuse here too: each entry point owns exactly one op.
crossChecks :: Width -> [(String, Bool)]
crossChecks width =
  [ ("old LT refuses", refused (projectMvpWorker want binary docHash sourceHash doc))
  , ("old Eq refuses", refused (projectEqualWorker want binary docHash sourceHash doc))
  , ("old Arithmetic refuses", refused (projectArithmeticPlan want binary docHash sourceHash doc))
  , ("old Predicate refuses", refused (projectPredicatePlan want binary docHash sourceHash doc))
  , ("old Chain refuses", refused (projectChainPlan want binary docHash sourceHash doc))
  , ("old ChainThree refuses", refused (projectChainThreePlan want binary docHash sourceHash doc))
  , ("old OrderCase refuses", refused (projectOrderCasePlan want binary docHash sourceHash doc))
  , ("old NeqCase refuses", refused (projectNeqCasePlan want binary docHash sourceHash doc))
  , ("old Negate refuses", refused (projectNegatePlan want method docHash sourceHash doc))
  , ("old Word refuses", refused (projectWordPlan want binary docHash sourceHash doc))
  , ("old Complement refuses", refused (projectWordComplementPlan want method docHash sourceHash doc))
  , ("old Literal refuses", refused (projectWordLiteralPlan want method docHash sourceHash doc))
  , ("old Word2Int refuses", refused (projectWord2IntPlan want method docHash sourceHash doc))
  , ("old Int2Word refuses", refused (projectInt2WordPlan want method docHash sourceHash doc))
  , ("old ShiftLiteral refuses", refused (projectWordShiftLiteralPlan want method docHash sourceHash doc))
  ]
  ++ [("sibling " ++ operationName other ++ " refuses",
        refused (projectWith other want method docHash sourceHash doc))
      | other <- widths, other /= width]
  where
    want = wanted width
    doc = base width
    binary = MethodSpec (mOwner method) (mName method) 0 1

main :: IO ()
main = do
  let perWidth width = positiveChecks width ++ modelChecks width
        ++ [(name, refused (project width doc)) | (name, doc) <- negativeDocuments width]
        ++ parameterChecks width ++ layoutChecks width ++ crossChecks width
      checks = [(show width ++ ": " ++ name, passed)
        | width <- widths, (name, passed) <- perWidth width]
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("WordNarrowCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
