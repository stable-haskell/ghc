-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused original Int64# <-> Word64# jvm64 source/physical-bank checks.
-- Synthetic documents below are unit models, not frontend captures or native
-- oracles. Full document validation and established source/document hashes
-- belong to the caller. Fresh original-op fixture capture and native/JAR
-- remain owed.
-- Strict build: pinned GHC -Wall -Werror, base only, existing project -i paths.
module Main (main) where

import Control.Monad (foldM)
import Data.Int (Int64)
import Data.List (nub)
import Data.Word (Word64)
import EqualProject (projectEqualWorker)
import Int64ToInt (projectInt64ToIntPlan)
import Int64Word64Cast (projectInt64ToWord64Plan, projectWord64ToInt64Plan)
import IntArithmetic (projectArithmeticPlan)
import IntBit (projectIntBitPlan)
import IntBitLiteral (projectIntBitLiteralPlan)
import IntChain (projectChainPlan)
import IntChainThree (projectChainThreePlan)
import IntNegate (projectNegatePlan)
import IntOrderCase (projectNeqCasePlan, projectOrderCasePlan)
import IntPredicate (projectPredicatePlan)
import IntToInt64 (projectIntToInt64Plan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WordBit (projectWordBitPlan)
import WordBitLiteral (projectWordBitLiteralPlan)
import WordCast (projectInt2WordPlan, projectWord2IntPlan)
import WordComplement (projectWordComplementPlan)
import WordLiteral (projectWordLiteralPlan)
import WordProject (projectWordPlan)

-- Distinct source reps, identical long bank carrier only on jvm64.
type Projector = WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan

data Lane = Lane
  { laneOp :: String
  , laneIn :: String
  , laneOut :: String
  , laneWorker :: String
  , laneProject :: Projector
  }

laneA, laneB :: Lane
laneA = Lane "int64ToWord64#" "int64" "word64" "rawInt64ToWord64" projectInt64ToWord64Plan
laneB = Lane "word64ToInt64#" "word64" "int64" "rawWord64ToInt64" projectWord64ToInt64Plan

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

wanted :: Lane -> WantedWorker
wanted lane = WantedWorker "main" "Main" (laneWorker lane) "v"

mkLocal :: JVal
mkLocal = JObj [("entity", JStr "binding"), ("name", JStr "x"),
  ("ns", JStr "v"), ("ord", JNum "0")]

mkBase :: Lane -> JVal
mkBase lane = JObj [("bindings", JArr [entry])]
  where
    global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
      ("name", JStr (laneWorker lane)), ("ns", JStr "v"), ("unit", JStr "main")]
    argument = JObj [("id", mkLocal), ("reps", JArr [JStr (laneIn lane)])]
    operation = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", mkLocal)]]),
      ("op", JObj [("k", JStr "primop"), ("name", JStr (laneOp lane))]),
      ("result_reps", JArr [JStr (laneOut lane)])]
    entry = JObj
      [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
      ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
          ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument]),
          ("body", operation), ("type_reps", JArr [JStr (laneOut lane)])])]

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

project :: Lane -> JVal -> Either String Plan
project lane = laneProject lane (wanted lane) method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: Lane -> JVal -> (Plan -> Bool) -> Bool
accepted lane doc predicate = case project lane doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

expectedCode :: [Op]
expectedCode =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: Lane -> [(String, Bool)]
positiveChecks lane =
  [ (laneOp lane ++ " exact 15-op copy, no arithmetic or conversion", accepts original (\plan ->
      pCode plan == expectedCode && length (pCode plan) == 15))
  , (laneOp lane ++ " physical slots and reserved ABI", accepts original (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved plan == exactReserved))
  , (laneOp lane ++ " source document target and admission bindings", accepts original (\plan ->
      pDocHash plan == docHash && pSrcHash plan == sourceHash && pMethod plan == method
        && pWorker plan == WorkerIdent "main" "Main" (laneWorker lane) "v"
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
  , (laneOp lane ++ " encode decode validate", accepts original roundTrip)
  , (laneOp lane ++ " key order irrelevant", accepts (reverseObjects original) roundTrip)
  , (laneOp lane ++ " nonrecursive top bind group", accepts (group False) roundTrip)
  , (laneOp lane ++ " recursive top bind group", accepts (group True) roundTrip)
  , (laneOp lane ++ " consistent renamed local", accepts (changeLocal "name" (JStr "renamed")) roundTrip)
  , (laneOp lane ++ " largest local ordinal", accepts (changeLocal "ord" (JNum "2147483647")) roundTrip)
  , (laneOp lane ++ " method label zero", acceptedMethod "b0")
  , (laneOp lane ++ " method label int32 maximum", acceptedMethod "b2147483647")
  , (laneOp lane ++ " valid global ordinal with unique selection", accepts
      (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) original) roundTrip)
  ]
  where
    original = mkBase lane
    accepts = accepted lane
    acceptedMethod name =
      case laneProject lane (wanted lane) (method {mName = name}) docHash sourceHash original of
        Right plan -> mName (pMethod plan) == name && roundTrip plan
        Left _ -> False
    group recursive = JObj [("bindings", JArr [JObj [("kind", JStr "bind"),
      ("rec", JBool recursive), ("binds", JArr [entryOf original])]])]
    entryOf (JObj [("bindings", JArr [entry])]) = entry
    entryOf _ = JNull
    changeLocal key value = alter (formalPath ++ [Key "id"]) (put key value)
      (alter (operandPath ++ [Key "var"]) (put key value) original)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- An independent interpreter of the exact physical traffic (not a cast op).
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
      (OLAStore, Wide value : Small index : WordBank : rest) -> case lookup index bank of
        Just _ -> Right (Machine rest slots ((index, value) : filter ((/= index) . fst) bank) False)
        Nothing -> Left "bank write out of range"
      (OIReturn, [Small 2]) -> Right (Machine [] slots bank True)
      _ -> Left ("unexpected physical traffic: " ++ show instruction ++ " " ++ show stack)
    step _ _ = Left "instruction after return"

bitInputs :: [Word64]
bitInputs = nub ([0, 1, 7, 9223372036854775807, 9223372036854775808,
  9223372036854775809, maxBound - 1, maxBound, 0x0123456789abcdef, 0xfedcba9876543210]
  ++ concat [[2 ^ bit, 2 ^ bit - 1] | bit <- [0 .. 63 :: Int]])

-- Int64 and Word64 share the declared 64-bit image; only the SIGNED
-- interpretation differs. Unbounded Integer defines the signed reading
-- independently of host fromIntegral; Word64 preserves the bit image.
referenceResult :: Word64 -> Integer
referenceResult bits =
  let value = toInteger bits in if value >= 9223372036854775808 then value - 18446744073709551616 else value

observedSigned :: Word64 -> Integer
observedSigned bits = toInteger (fromIntegral bits :: Int64)

observedUnsigned :: Word64 -> Integer
observedUnsigned bits = toInteger (fromIntegral bits :: Word64)

modelChecks :: Lane -> [(String, Bool)]
modelChecks lane =
  [(laneOp lane ++ " bank bits and interpretation " ++ show bits, accepted lane (mkBase lane) (\plan ->
    case execute plan bits of
      Right (result, untouched) -> result == bits && untouched == sentinel
        && observedSigned result == referenceResult bits
        && observedUnsigned result == toInteger bits
      Left _ -> False)) | bits <- bitInputs]

-- Wrong-bank/return mutants must be observable even for an identity operation.
-- No source is rewritten: these are deliberate in-memory physical unit mutants.
modelDiscriminationChecks :: Lane -> [(String, Bool)]
modelDiscriminationChecks lane = case project lane (mkBase lane) of
  Left _ -> [(laneOp lane ++ " model mutant prerequisite", False)]
  Right plan ->
    [(laneOp lane ++ " model detects wrong input bank", detects (plan {pCode = wrongRead (pCode plan)}))
    ,(laneOp lane ++ " model detects collateral bank1 write", detects (plan {pCode = wrongWrite (pCode plan)}))
    ,(laneOp lane ++ " model detects non-RETURN2", detects (plan {pCode = map wrongStatus (pCode plan)}))]
  where
    detects altered = any (\bits -> execute altered bits /= Right (bits, sentinel)) bitInputs
    wrongRead (entryLabel : OALoad 1 : OGetField : OLdcInt 0 : rest) =
      entryLabel : OALoad 1 : OGetField : OLdcInt 1 : rest
    wrongRead _ = []
    wrongWrite code = case reverse code of
      OIReturn : OLdcInt 2 : OLAStore : OLLoad 4 : OLdcInt 0 : rest ->
        reverse (OIReturn : OLdcInt 2 : OLAStore : OLLoad 4 : OLdcInt 1 : rest)
      _ -> []
    wrongStatus (OLdcInt 2) = OLdcInt 0
    wrongStatus other = other

negativeDocuments :: Lane -> [(String, JVal)]
negativeDocuments lane =
  [ (tag "nonobject", JNull)
  , (tag "missing worker", JObj [("bindings", JArr [])])
  , (tag "nonarray bindings", JObj [("bindings", selected)])
  , (tag "nested is not top", JObj [("bindings", JArr [JObj [("body", selected)]])])
  , (tag "ambiguous exact worker", JObj [("bindings", JArr [selected, selected])])
  , (tag "ambiguous ordinal workers", JObj [("bindings", JArr [selected,
      alter [Key "binder", Key "id"] (put "ord" (JNum "1")) selected])])
  , (tag "duplicate document key", duplicate "bindings" (JArr []) original)
  , (tag "duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) original)
  , (tag "duplicate formal id", alter formalPath (duplicate "id" mkLocal) original)
  , (tag "duplicate binder id", alter (bindingPath ++ [Key "binder"]) (duplicate "id" mkGlobal) original)
  , (tag "duplicate rhs update", alter rhsPath (duplicate "update" (JStr "reentrant")) original)
  , (tag "duplicate op result", alter bodyPath (duplicate "result_reps" (JArr [JStr (laneOut lane)])) original)
  , (tag "nonobject formal", alter formalPath (const JNull) original)
  , (tag "nonobject operand", alter operandPath (const (JArr [])) original)
  , (tag "nonobject op", alter (bodyPath ++ [Key "op"]) (const JNull) original)
  , (tag "global field parent", alter (bindingPath ++ [Key "binder", Key "id"]) (put "parent" (JStr "T")) original)
  , (tag "missing binder id", alter (bindingPath ++ [Key "binder"]) (dropKey "id") original)
  , (tag "empty formal name", alter (formalPath ++ [Key "id"]) (put "name" (JStr "")) original)
  , (tag "duplicate operand identity key", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) original)
  , (tag "qualified formal", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) original)
  , (tag "nonordinal formal", alter (formalPath ++ [Key "id"]) (dropKey "ord") original)
  , (tag "no formal", alter rhsPath (put "args" (JArr [])) original)
  , (tag "dummy second formal", alter rhsPath (put "args" (JArr [argument, argument])) original)
  , (tag "capture", alter rhsPath (put "free" (JArr [mkLocal])) original)
  , (tag "constructor rhs", alter rhsPath (put "kind" (JStr "con")) original)
  , (tag "no input rep", alter formalPath (put "reps" (JArr [])) original)
  , (tag "multiple input reps", alter formalPath (put "reps" (JArr [JStr (laneIn lane), JStr (laneIn lane)])) original)
  , (tag "no output rep", alter rhsPath (put "type_reps" (JArr [])) original)
  , (tag "multiple result reps", alter bodyPath (put "result_reps" (JArr [JStr (laneOut lane), JStr (laneOut lane)])) original)
  , (tag "no operand", alter bodyPath (put "args" (JArr [])) original)
  , (tag "two operands", alter bodyPath (put "args" (JArr [JObj [("var", mkLocal)], JObj [("var", mkLocal)]])) original)
  , (tag "literal operand", alter operandPath (const literal) original)
  , (tag "literal plus variable", alter operandPath (put "lit" literal) original)
  , (tag "operand extra key", alter operandPath (put "extra" (JBool True)) original)
  , (tag "operand lacks ordinal", alter (operandPath ++ [Key "var"]) (dropKey "ord") original)
  , (tag "duplicate operation name", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr (laneOp lane))) original)
  , (tag "foreign operation", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) original)
  , (tag "unlifted top binder", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr (laneIn lane)])) original)
  ]
  ++ [(tag ("missing rhs " ++ key), alter rhsPath (dropKey key) original)
      | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
  ++ [(tag ("missing body " ++ key), alter bodyPath (dropKey key) original)
      | key <- ["e", "op", "args", "result_reps"]]
  ++ [(tag ("update " ++ mode), alter rhsPath (put "update" (JStr mode)) original)
      | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
  ++ [(tag ("wrong formal rep " ++ rep), alter formalPath (put "reps" (JArr [JStr rep])) original)
      | rep <- filter (/= laneIn lane) ["lifted", "int", "word", "word64", "int64", "int8", "word8", "addr", "void"]]
  ++ [(tag ("wrong rhs result " ++ rep), alter rhsPath (put "type_reps" (JArr [JStr rep])) original)
      | rep <- filter (/= laneOut lane) ["lifted", "int", "word", "word64", "int64", "void"]]
  ++ [(tag ("wrong op result " ++ rep), alter bodyPath (put "result_reps" (JArr [JStr rep])) original)
      | rep <- filter (/= laneOut lane) ["lifted", "int", "word", "word64", "int64", "void"]]
  ++ [(tag ("body shape " ++ shape), alter bodyPath (put "e" (JStr shape)) original)
      | shape <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
  ++ [(tag ("wrong original operation " ++ name), alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) original)
      | name <- filter (/= laneOp lane)
          ["word2Int#", "int2Word#", "intToInt64#", "int64ToInt#", "int64ToWord64#", "word64ToInt64#", "int8ToInt#", "+#", "-#", "*#", "not#", "negateInt#", "plusWord#", "intToWord64#", "word64ToInt#", "chr#"]]
  ++ [(tag ("operand full identity " ++ key), alter (operandPath ++ [Key "var"]) (put key value) original)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("ord", JNum "1"), ("parent", JStr "x")]]
  ++ [(tag ("formal identity " ++ key), alter (formalPath ++ [Key "id"]) (put key value) original)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("parent", JStr "x")]]
  ++ [(tag ("top identity " ++ key), alter (bindingPath ++ [Key "binder", Key "id"]) (put key (JStr "other")) original)
      | key <- ["entity", "module", "name", "ns", "unit"]]
  ++ [(tag ("malformed ordinal " ++ show value), alter (formalPath ++ [Key "id"]) (put "ord" value) original)
      | value <- [JStr "0", JNum "-1", JNum "01", JNum "2147483648", JNum "1.0", JNum "", JNum "\x0661"]]
  where
    tag name = laneOp lane ++ " " ++ name
    original = mkBase lane
    selected = case original of
      JObj [("bindings", JArr [entry])] -> entry
      _ -> JNull
    mkGlobal = case original of
      JObj [("bindings", JArr [JObj [("binder", JObj binderFields)]])] ->
        case lookup "id" binderFields of
          Just ident -> ident
          Nothing -> JNull
      _ -> JNull
    argument = case original of
      JObj [("bindings", JArr [JObj [("rhs", JObj rhsFields)]])] ->
        case lookup "args" rhsFields of
          Just (JArr [only]) -> only
          _ -> JNull
      _ -> JNull
    literal = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr (laneIn lane)), ("value", JStr "0")])]

parameterChecks :: Lane -> [(String, Bool)]
parameterChecks lane =
  [(laneOp lane ++ " bad method name " ++ show name, refused (call (wanted lane) (method {mName = name}) docHash sourceHash))
      | name <- ["", "b", "b-1", "bnotdigits", "b\x0661", "b1\n", "b00", "b01", "b2147483648"]]
  ++ [(laneOp lane ++ " bad owner", refused (call (wanted lane) (method {mOwner = "java/lang/Object"}) docHash sourceHash))
     ,(laneOp lane ++ " empty worker", refused (call ((wanted lane) {wwName = ""}) method docHash sourceHash))
     ,(laneOp lane ++ " wrong namespace", refused (call ((wanted lane) {wwNs = "d"}) method docHash sourceHash))
     ,(laneOp lane ++ " bad source hash", refused (call (wanted lane) method docHash "bad"))]
  ++ [(laneOp lane ++ " bad document hash " ++ show digest, refused (call (wanted lane) method digest sourceHash))
      | digest <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  where
    call want target digest source = laneProject lane want target digest source (mkBase lane)

layoutChecks :: Lane -> [(String, Bool)]
layoutChecks lane = case project lane (mkBase lane) of
  Left _ -> [(laneOp lane ++ " layout prerequisite", False)]
  Right plan ->
    [ (laneOp lane ++ " overlap refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    , (laneOp lane ++ " split long refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
    , (laneOp lane ++ " upper half refuses", refused (validatePlan (plan {pCode = map (\instruction ->
        if instruction == OLLoad 2 then OLLoad 3 else instruction) (pCode plan)})))
    , (laneOp lane ++ " uninitialized input refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 2) (pCode plan)})))
    , (laneOp lane ++ " uninitialized result refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    , (laneOp lane ++ " slot limit refuses", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    , (laneOp lane ++ " instruction limit refuses", refused (validatePlan (plan {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    , (laneOp lane ++ " wrong slot type refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyInt, SlotDecl 4 2 TyLong]})))
    ]

-- Direct calls keep old source gates independent of parent route counts.
-- No old projector may claim either new envelope merely because its
-- transport is also long, and neither new projector may claim the other's
-- envelope or any older lane. These are unit models, not captures.
crossChecks :: [(String, Bool)]
crossChecks =
  [ ("int64ToWord64# refuses word64ToInt64# envelope",
      refused (projectInt64ToWord64Plan (wanted laneA) method docHash sourceHash (mkBase laneB)))
  , ("word64ToInt64# refuses int64ToWord64# envelope",
      refused (projectWord64ToInt64Plan (wanted laneB) method docHash sourceHash (mkBase laneA)))
  ]
  ++ concat [[("old " ++ label ++ " refuses " ++ laneOp lane,
      refused (oldProject (wanted lane) binary docHash sourceHash (mkBase lane)))
      | lane <- [laneA, laneB]]
      | (label, oldProject) <-
          [ ("LT", projectMvpWorker), ("Eq", projectEqualWorker)
          , ("OrderCase", projectOrderCasePlan), ("NeqCase", projectNeqCasePlan)]]
  ++ concat [[("old " ++ label ++ " refuses " ++ laneOp lane,
      refused (oldProject (wanted lane) binary docHash sourceHash (mkBase lane)))
      | lane <- [laneA, laneB]]
      | (label, oldProject) <-
          [ ("Arithmetic", projectArithmeticPlan), ("Predicate", projectPredicatePlan)
          , ("Chain", projectChainPlan), ("ChainThree", projectChainThreePlan)
          , ("Word", projectWordPlan)
          , ("WordBit", projectWordBitPlan), ("IntBit", projectIntBitPlan)]]
  ++ concat [[("old " ++ label ++ " refuses " ++ laneOp lane,
      refused (oldProject (wanted lane) method docHash sourceHash (mkBase lane)))
      | lane <- [laneA, laneB]]
      | (label, oldProject) <-
          [ ("Negate", projectNegatePlan)
          , ("Complement", projectWordComplementPlan), ("Literal", projectWordLiteralPlan)
          , ("Word2Int", projectWord2IntPlan), ("Int2Word", projectInt2WordPlan)
          , ("WordBitLiteral", projectWordBitLiteralPlan), ("IntBitLiteral", projectIntBitLiteralPlan)
          , ("IntToInt64", projectIntToInt64Plan), ("Int64ToInt", projectInt64ToIntPlan)]]
  ++ [("new " ++ laneOp lane ++ " refuses original " ++ name, refused (laneProject lane (wanted lane) method docHash sourceHash doc)
        && case oldProject (WantedWorker "main" "Main" worker "v") method docHash sourceHash doc of
          Right plan -> validatePlan plan == Right () && aGate (pAdmission plan) == planGate
          Left _ -> False)
     | lane <- [laneA, laneB]
     , (name, fromRep, toRep, worker, oldProject) <-
         [("intToInt64#", "int", "int64", "rawIntToInt64", projectIntToInt64Plan)
         ,("int64ToInt#", "int64", "int", "rawInt64ToInt", projectInt64ToIntPlan)]
     , let doc = alter formalPath (put "reps" (JArr [JStr fromRep]))
            (alter rhsPath (put "type_reps" (JArr [JStr toRep]))
              (alter bodyPath (put "result_reps" (JArr [JStr toRep]))
                (alter (bodyPath ++ [Key "op"]) (put "name" (JStr name))
                  (alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr worker))
                    (mkBase laneA)))))]
  where
    binary = MethodSpec (mOwner method) (mName method) 0 1

gateChecks :: Lane -> [(String, Bool)]
gateChecks lane = case project lane (mkBase lane) of
  Left _ -> [(laneOp lane ++ " gate prerequisites", False)]
  Right plan ->
    [(laneOp lane ++ " old v1 admission unchanged", aGate (pAdmission plan) == planGate && roundTrip plan)
    ,(laneOp lane ++ " unknown gate refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aGate = "native-plan-v2"}})))
    ,(laneOp lane ++ " admission document mismatch refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aDocHash = sourceHash}})))
    ,(laneOp lane ++ " admission source mismatch refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aSrcHash = docHash}})))]

main :: IO ()
main = do
  let lanes = [laneA, laneB]
      checks = concatMap positiveChecks lanes ++ concatMap modelChecks lanes
        ++ concatMap modelDiscriminationChecks lanes
        ++ concat [(name, refused (project lane doc)) | lane <- lanes, (name, doc) <- negativeDocuments lane]
        ++ concatMap parameterChecks lanes ++ concatMap layoutChecks lanes
        ++ crossChecks ++ concatMap gateChecks lanes
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Int64Word64CastCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
