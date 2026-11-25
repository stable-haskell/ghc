-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure source-admission, wire/layout and independent arithmetic controls.
-- Synthetic documents are not frontend captures or a native oracle. Complete
-- original-document admission and established byte hashes remain caller-owned.
-- The physical model uses Int64/Word64, Int32 and Data.Bits; expectations use
-- independent unbounded Integer multiplication/division/modulo. Only counts
-- 0..N-1 have a GHC-semantic reference; JVM out-of-range masking is separate.
-- Strict future build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- using existing plan-model, jstg-reader, jstg-lowerer and worker-encoder paths.
-- All compiled checks, fresh frontend capture and native/JAR runs are UNRUN.
module Main (main) where

import Data.Bits ((.&.), shiftL, shiftR)
import Data.Int (Int32, Int64)
import Data.Word (Word64)
import SizedIntShift (projectSizedIntShiftPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawShiftInt8" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj [("entity", JStr "binding"), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum ordinal)]

first, second, global :: JVal
first = local "x" "0"
second = local "n" "1"
global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawShiftInt8"), ("ns", JStr "v"), ("unit", JStr "main")]

data Width = W8 | W16 | W32
  deriving (Eq, Show)

sourceRep :: Width -> String
sourceRep W8 = "int8"
sourceRep W16 = "int16"
sourceRep W32 = "int32"

modulus :: Width -> Integer
modulus W8 = 256
modulus W16 = 65536
modulus W32 = 4294967296

other :: Width -> Width
other W8 = W16
other W16 = W32
other W32 = W8

var :: JVal -> JVal
var ident = JObj [("var", ident)]

argFor :: Width -> JVal -> JVal
argFor width ident = JObj [("id", ident), ("reps", JArr [JStr (sourceRep width)])]

argInt :: JVal -> JVal
argInt ident = JObj [("id", ident), ("reps", JArr [JStr "int"])]

entryFor :: Width -> String -> [JVal] -> JVal
entryFor width operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [argFor width first, argInt second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op"),
       ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
       ("result_reps", JArr [JStr (sourceRep width)])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
     ("type_reps", JArr [JStr (sourceRep width)]), ("update", JStr "reentrant")])]

documentFor :: Width -> String -> [JVal] -> JVal
documentFor width operation operands = JObj [("bindings", JArr [entryFor width operation operands])]

base :: JVal
base = documentFor W8 "uncheckedShiftLInt8#" [var first, var second]

data Step = Key String | Index Int
  deriving (Show)

-- A wrong path leaves the positive unchanged: its refusal assertion fails.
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

bindingPath, rhsPath, bodyPath, formalPath, operandPath, countFormalPath, countOperandPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalPath = rhsPath ++ [Key "args", Index 0]
operandPath = bodyPath ++ [Key "args", Index 0]
countFormalPath = rhsPath ++ [Key "args", Index 1]
countOperandPath = bodyPath ++ [Key "args", Index 1]

project :: JVal -> Either String Plan
project = projectSizedIntShiftPlan wanted method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted doc predicate = case project doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

-- Independent expected physical templates, including RL pre-mask and the
-- literal signed-narrowing pair. Every row is original, not a relabelled Word.
operations :: [(Width, String, Op, [Op], [Op])]
operations =
  [(W8, "uncheckedShiftLInt8#", OLShl, [], narrow 56),
   (W8, "uncheckedShiftRAInt8#", OLShr, [], []),
   (W8, "uncheckedShiftRLInt8#", OLUShr, [OLdcLong 255, OLAnd], narrow 56),
   (W16, "uncheckedShiftLInt16#", OLShl, [], narrow 48),
   (W16, "uncheckedShiftRAInt16#", OLShr, [], []),
   (W16, "uncheckedShiftRLInt16#", OLUShr, [OLdcLong 65535, OLAnd], narrow 48),
   (W32, "uncheckedShiftLInt32#", OLShl, [], narrow 32),
   (W32, "uncheckedShiftRAInt32#", OLShr, [], []),
   (W32, "uncheckedShiftRLInt32#", OLUShr, [OLdcLong 4294967295, OLAnd], narrow 32)]
  where
    narrow amount = [OLdcInt amount, OLShl, OLdcInt amount, OLShr]

widthBits :: Width -> Integer
widthBits W8 = 8
widthBits W16 = 16
widthBits W32 = 32

expectedCode :: Op -> [Op] -> [Op] -> [Op]
expectedCode operation before after =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OLLoad 2 ]
  ++ before ++ [OLLoad 4, OL2I, operation] ++ after
  ++ [OLStore 6, OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

changeLocal :: [Step] -> [Step] -> String -> JVal -> JVal -> JVal
changeLocal formalSite operandSite key value =
  alter (formalSite ++ [Key "id"]) (put key value)
    . alter (operandSite ++ [Key "var"]) (put key value)

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("exact physical row " ++ name, accepted (documentFor width name [var first, var second])
      (\plan -> pCode plan == expectedCode physical before after && roundTrip plan
        && length (pCode plan) == (23 + length before + length after)))
  | (width, name, physical, before, after) <- operations]
  ++ [("fixed slots and ABI", accepted base (\plan -> pReserved plan == exactReserved
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]))
     ,("bound worker/method/hashes/v1.3", accepted base (\plan ->
        pWorker plan == WorkerIdent "main" "Main" "rawShiftInt8" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV13))
     ,("same short name distinct full ordinal", accepted
        (changeLocal countFormalPath countOperandPath "name" (JStr "x") base) roundTrip)
     ,("max local ord full equality", accepted
        (changeLocal formalPath operandPath "ord" (JNum "2147483647") base) roundTrip)
     ,("consistent local rename", accepted
        (changeLocal formalPath operandPath "name" (JStr "renamed") base) roundTrip)
     ,("top canonical ordinal", accepted
        (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
     ,("bind-group top selection", accepted (JObj [("bindings", JArr
        [JObj [("kind", JStr "bind"), ("rec", JBool False),
          ("binds", JArr [entryFor W8 "uncheckedShiftLInt8#" [var first, var second]])]])]) roundTrip)
     ,("object order irrelevant", accepted (reverseObjects base) roundTrip)
     ,("canonical maximum method label", case projectSizedIntShiftPlan wanted
          (method {msName = "b2147483647"}) docHash sourceHash base of
            Left _ -> False
            Right plan -> roundTrip plan)
     ,("existing uppercase hex contract", case projectSizedIntShiftPlan wanted method
          (replicate 64 'A') (replicate 64 'B') base of
            Left _ -> False
            Right plan -> roundTrip plan)]

-- The complete bank/local/operand-stack path is interpreted. JVM conversion
-- keeps low 32 bits; long shifts use low 6 count bits. This physical fact
-- supplies NO Haskell compatibility statement for invalid unchecked counts.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan left right = go (pCode plan) [] [] (left, right)
  where
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int64, Int64) -> Either String (Int64, Int64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt n : ops) stack locals bank = go ops (Small n : stack) locals bank
    go (OLdcLong n : ops) stack locals bank = go ops (Wide (fromInteger n) : stack) locals bank
    go (OLALoad : ops) (Small 0 : BankValue : stack) locals bank = go ops (Wide (fst bank) : stack) locals bank
    go (OLALoad : ops) (Small 1 : BankValue : stack) locals bank = go ops (Wide (snd bank) : stack) locals bank
    go (OLStore slot : ops) (Wide n : stack) locals bank =
      go ops stack ((slot, n) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just n -> go ops (Wide n : stack) locals bank
    go (OL2I : ops) (Wide n : stack) locals bank =
      go ops (Small (toInteger (fromIntegral n :: Int32)) : stack) locals bank
    go (OLShl : ops) (Small n : Wide value : stack) locals bank =
      go ops (Wide (shiftL value (fromInteger (n `mod` 64))) : stack) locals bank
    go (OLShr : ops) (Small n : Wide value : stack) locals bank =
      go ops (Wide (shiftR value (fromInteger (n `mod` 64))) : stack) locals bank
    go (OLUShr : ops) (Small n : Wide value : stack) locals bank =
      go ops (Wide (fromIntegral (shiftR (fromIntegral value :: Word64)
        (fromInteger (n `mod` 64)))) : stack) locals bank
    go (OLAnd : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l .&. r) : stack) locals bank
    go (OLAStore : ops) (Wide n : Small 0 : BankValue : stack) locals (_, countBank) =
      go ops stack locals (n, countBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

-- This reference uses only unbounded arithmetic, modulo and floor division.
-- It never calls the physical model's Data.Bits or fixed-width conversions.
signedN :: Width -> Integer -> Integer
signedN width value =
  let bits = value `mod` modulus width
  in if bits >= modulus width `div` 2 then bits - modulus width else bits

reference :: Width -> Op -> Integer -> Integer -> Either String Integer
reference width direction value count
  | count < 0 || count >= widthBits width = Left "undefined unchecked count: no oracle result"
  | value < negate half || value >= half = Left "not a canonical signed IntN input"
  | direction == OLShl = Right (signedN width (value * 2 ^ count))
  | direction == OLShr = Right (value `div` (2 ^ count))
  | direction == OLUShr = Right (signedN width ((value `mod` modulus width) `div` (2 ^ count)))
  | otherwise = Left "not a sized Int shift"
  where
    half = modulus width `div` 2

modelInputs :: Width -> [Int64]
modelInputs width = map fromInteger
  [negate half, 1 - half, -3, -2, -1, 0, 1, 2, 3, half - 2, half - 1]
  where
    half = modulus width `div` 2

modelChecks :: [(String, Bool)]
modelChecks =
  [("Integer/physical model " ++ name ++ " " ++ show (value, count),
      accepted (documentFor width name [var first, var second]) (\plan ->
        case reference width physical (toInteger value) count of
          Left _ -> False
          Right expected -> runPlan plan value (fromInteger count) == Right (fromInteger expected, fromInteger count)))
  | (width, name, physical, _, _) <- operations, value <- modelInputs width,
      count <- [0, 1, widthBits width `div` 2, widthBits width - 1]]
  ++ [("RL pre-mask mutant discriminates " ++ name, accepted (documentFor width name [var first, var second]) (\plan ->
        runPlan (plan {pCode = stripMask (pCode plan)}) (-1) 1
          /= Right (fromInteger (modulus width `div` 2 - 1), 1)))
      | (width, name, OLUShr, _, _) <- operations]
  ++ [("RL post-narrow mutant at count0 " ++ name, accepted (documentFor width name [var first, var second]) (\plan ->
        runPlan (plan {pCode = stripNarrow (pCode plan)}) (-1) 0 /= Right (-1, 0)))
      | (width, name, OLUShr, _, _) <- operations]
  ++ [("L post-narrow mutant wraps topbit " ++ name, accepted (documentFor width name [var first, var second]) (\plan ->
        runPlan (plan {pCode = stripNarrow (pCode plan)}) (fromInteger (modulus width `div` 4)) 1
          /= Right (fromInteger (negate (modulus width `div` 2)), 1)))
      | (width, name, OLShl, _, _) <- operations]
  ++ [("RA and RL discriminate negative input " ++ show width,
        accepted (documentFor width arithmetic [var first, var second]) (\ra ->
          accepted (documentFor width logical [var first, var second]) (\rl ->
            runPlan ra (-1) 1 == Right (-1, 1)
            && runPlan rl (-1) 1 == Right (fromInteger (modulus width `div` 2 - 1), 1))))
      | width <- [W8, W16, W32],
        let arithmetic = "uncheckedShiftRAInt" ++ show (widthBits width) ++ "#",
        let logical = "uncheckedShiftRLInt" ++ show (widthBits width) ++ "#"]
  ++ [("RA/RL opcode mutant discriminates " ++ name, accepted (documentFor width name [var first, var second]) (\plan ->
        runPlan (plan {pCode = map flipRight (pCode plan)}) (-1) 1 /= runPlan plan (-1) 1))
      | (width, name, OLShr, _, _) <- operations]
  ++ [("undefined count remains without oracle " ++ name ++ " " ++ show count,
        refused (reference width physical (-1) count))
      | (width, name, physical, _, _) <- operations,
        count <- [-1, widthBits width, widthBits width + 1, 63, 64, 4294967297]]
  ++ [("physical low-count masking only " ++ name, accepted (documentFor width name [var first, var second]) (\plan ->
        runPlan plan (-3) 4294967297 == fmap (\(value, _) -> (value, 4294967297)) (runPlan plan (-3) 1)))
      | (width, name, _, _, _) <- operations]
  where
    stripMask (OLdcLong _ : OLAnd : rest) = stripMask rest
    stripMask (op : rest) = op : stripMask rest
    stripMask [] = []
    stripNarrow (OLdcInt _ : OLShl : OLdcInt _ : OLShr : rest) = stripNarrow rest
    stripNarrow (op : rest) = op : stripNarrow rest
    stripNarrow [] = []
    flipRight OLShr = OLUShr
    flipRight op = op

-- Explicit numeric observations exercise count0 sign restoration, negative
-- floor division, logical topbit clearing, MIN/MAX, zero and left wrapping.
boundaryChecks :: [(String, Bool)]
boundaryChecks =
  [("numeric boundary " ++ name ++ " " ++ show (value, count),
      accepted (documentFor width name [var first, var second]) (\plan ->
        reference width physical value count == Right expected
        && runPlan plan (fromInteger value) (fromInteger count) == Right (fromInteger expected, fromInteger count)))
  | (width, name, physical, _, _) <- operations,
    let half = modulus width `div` 2,
    (value, count, expected) <- case physical of
      OLShl -> [(negate half, 1, 0), (half - 1, 1, -2), (-1, 0, -1), (1, widthBits width - 1, negate half), (0, 1, 0)]
      OLShr -> [(negate half, widthBits width - 1, -1), (-3, 1, -2), (-1, 0, -1), (half - 1, 1, (half - 1) `div` 2), (0, 1, 0)]
      OLUShr -> [(negate half, 0, negate half), (-1, 0, -1), (-1, 1, half - 1), (negate half, widthBits width - 1, 1), (0, 1, 0)]
      _ -> []]

widthChecks :: [(String, Bool)]
widthChecks =
  [("row-bound rep " ++ name ++ " " ++ show path ++ " " ++ rep,
      refused (project (alter path (put key (JArr [JStr rep])) (documentFor width name [var first, var second]))))
  | (width, name, _, _, _) <- operations
  , (path, key) <- [(formalPath, "reps"), (rhsPath, "type_reps"), (bodyPath, "result_reps")]
  , rep <- ["word8", "word16", "word32", "word", "int", "int64", "float", "lifted", "void", sourceRep (other width)]]
  ++ [("count rep " ++ name ++ " " ++ rep, refused (project
        (alter countFormalPath (put "reps" (JArr [JStr rep])) (documentFor width name [var first, var second]))))
      | (width, name, _, _, _) <- operations, rep <- ["word", sourceRep width, "int8", "int16", "int32", "int64", "void"]]
  ++ [("consistent other-width relabel " ++ name, refused (project
        (alter formalPath (put "reps" (JArr [JStr rep]))
          (alter rhsPath (put "type_reps" (JArr [JStr rep]))
            (alter bodyPath (put "result_reps" (JArr [JStr rep])) (documentFor width name [var first, var second]))))))
      | (width, name, _, _, _) <- operations, let rep = sourceRep (other width)]

-- Exercise the shared refusal envelope for every original row, including
-- both value/count literal positions and source-order/full-identity controls.
rowRefusalChecks :: [(String, Bool)]
rowRefusalChecks =
  [(name ++ " " ++ label, refused (project changed))
  | (width, name, _, _, _) <- operations,
    let original = documentFor width name [var first, var second],
    (label, changed) <-
      [("source order", documentFor width name [var second, var first])
      ,("repeated source value", documentFor width name [var first, var first])
      ,("literal source value", documentFor width name [literal (sourceRep width), var second])
      ,("literal count", documentFor width name [var first, literal "int"])
      ,("capture", alter rhsPath (put "free" (JArr [first])) original)
      ,("updatable", alter rhsPath (put "update" (JStr "updatable")) original)
      ,("case body", alter bodyPath (put "e" (JStr "case")) original)
      ,("foreign operation", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) original)
      ,("operand ordinal impostor", alter (countOperandPath ++ [Key "var"]) (put "ord" (JNum "9")) original)
      ,("value parent must be absent", changeLocal formalPath operandPath "parent" (JStr "") original)]]
  where
    literal rep = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr rep), ("value", JStr "1")])]

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [("reversed operands", documentFor W8 "uncheckedShiftLInt8#" [var second, var first])
  ,("repeated operand", documentFor W8 "uncheckedShiftLInt8#" [var first, var first])
  ,("literal count", documentFor W8 "uncheckedShiftLInt8#" [var first, JObj [("lit", JObj
      [("l", JStr "number"), ("type", JStr "int"), ("value", JStr "1")])]])
  ,("duplicate formal identities", alter countFormalPath (put "id" first)
      (alter countOperandPath (put "var" first) base))
  ,("field namespace is not normalized", changeLocal formalPath operandPath "ns" (JStr "f")
      (changeLocal formalPath operandPath "parent" (JStr "Field") base))
  ,("value parent absent, including empty parent", changeLocal formalPath operandPath "parent" (JStr "") base)
  ,("reversed formal rep order", alter rhsPath (put "args" (JArr [argInt first, argFor W8 second])) base)
  ,("extra formal key", alter formalPath (put "extra" (JBool True)) base)
  ,("extra op key", alter (bodyPath ++ [Key "op"]) (put "extra" (JBool True)) base)
  ,("extra operand key", alter operandPath (put "extra" (JBool True)) base)
  ,("capture", alter rhsPath (put "free" (JArr [first])) base)
  ,("nonclosure", alter rhsPath (put "kind" (JStr "con")) base)
  ,("foreign", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  ,("malformed document", JArr [])
  ,("missing bindings", JObj [])
  ,("empty bindings", JObj [("bindings", JArr [])])
  ,("ambiguous worker", JObj [("bindings", JArr
      [entryFor W8 "uncheckedShiftLInt8#" [var first, var second], entryFor W8 "uncheckedShiftRLInt8#" [var first, var second]])])
  ,("ordinal ambiguity", JObj [("bindings", JArr [entryFor W8 "uncheckedShiftLInt8#" [var first, var second],
      alter [Key "binder", Key "id"] (put "ord" (JNum "1")) (entryFor W8 "uncheckedShiftLInt8#" [var first, var second])])])]
  ++ [("missing " ++ name ++ " at " ++ show path, alter path (dropKey name) base)
      | (path, names) <- [(bindingPath, ["binder", "rhs"]), (rhsPath, ["args", "body", "kind", "free", "type_reps", "update"]),
          (bodyPath, ["args", "e", "op", "result_reps"]), (formalPath, ["id", "reps"]), (countFormalPath, ["id", "reps"])]
      , name <- names]
  ++ [("duplicate shape " ++ show path, alter path (duplicate key value) base)
      | (path, key, value) <- [([], "bindings", JArr []), (bindingPath, "rhs", JObj []),
          (rhsPath, "body", JObj []), (bodyPath, "e", JStr "op"), (formalPath, "id", first),
          (countFormalPath, "id", second), (bodyPath ++ [Key "op"], "name", JStr "uncheckedShiftLInt8#")]]
  ++ [("invalid identity " ++ show path ++ " " ++ key, alter path (put key value) base)
      | path <- identityPaths
      , (key, value) <- [("ns", JStr "f"), ("entity", JStr "data-con"), ("parent", JStr ""),
          ("unit", JStr "other"), ("module", JStr "Other"), ("name", JStr "")]]
  ++ [("identity duplicate " ++ show path, alter path (duplicate "name" (JStr "x")) base)
      | path <- identityPaths]
  ++ [("typed ordinal " ++ show path ++ " " ++ show value, alter path (put "ord" value) base)
      | path <- identityPaths, value <- [JNum "-1", JNum "01", JNum "1.0", JNum "2147483648", JStr "0", JBool True]]
  ++ [("missing local/operand identity " ++ name ++ " " ++ show path, alter path (dropKey name) base)
      | path <- drop 1 identityPaths, name <- ["ord", "entity", "name", "ns"]]
  ++ [("full operand mismatch " ++ show path ++ " " ++ key, alter path (put key value) base)
      | path <- [operandPath ++ [Key "var"], countOperandPath ++ [Key "var"]]
      , (key, value) <- [("ord", JNum "4"), ("name", JStr "decoy")]]
  ++ [("consistently malformed local ordinal " ++ show value,
        changeLocal formalPath operandPath "ord" value base)
      | value <- [JNum "01", JNum "1.0", JNum "2147483648", JStr "0"]]
  ++ [("qualified local/operand " ++ show path, alter path
        (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
      | path <- drop 1 identityPaths]
  ++ [("wrong update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("nested body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "lit", "tick"]]
  ++ [("different primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRAWord8#", "uncheckedShiftLWord8#",
          "uncheckedShiftLInt16#", "uncheckedShiftRLInt32#", "uncheckedIShiftL64#", "andWord8#", "negateInt8#",
          "intToInt8#", "uncheckedShiftLInt8", "plusInt8#"]]
  ++ [("formal arity " ++ show (length args), alter rhsPath (put "args" (JArr args)) base)
      | args <- [[], [argFor W8 first], [argFor W8 first, argInt second, argInt (local "z" "0")]]]
  ++ [("operand arity " ++ show (length args), alter bodyPath (put "args" (JArr args)) base)
      | args <- [[], [var first], [var first, var second, var first]]]
  ++ [("empty/multiple reps " ++ show path, alter path (put key reps) base)
      | (path, key) <- [(formalPath, "reps"), (countFormalPath, "reps"), (rhsPath, "type_reps"), (bodyPath, "result_reps")]
      , reps <- [JArr [], JArr [JStr "int8", JStr "int"]]]
  ++ [("wrong top reps", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int8"])) base)]
  where
    identityPaths = [bindingPath ++ [Key "binder", Key "id"], formalPath ++ [Key "id"],
      countFormalPath ++ [Key "id"], operandPath ++ [Key "var"], countOperandPath ++ [Key "var"]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("fixed banks " ++ show (x, y), refused
      (projectSizedIntShiftPlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2)]]
  ++ [("hash refusal " ++ show hash, refused (projectSizedIntShiftPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("source hash refusal", refused (projectSizedIntShiftPlan wanted method docHash "bad" base))]
  ++ [("method name " ++ name, refused
        (projectSizedIntShiftPlan wanted (method {msName = name}) docHash sourceHash base))
      | name <- ["", "b", "b-1", "b+1", "b01", "b2147483648", "entry"]]
  ++ [("method owner " ++ owner, refused
        (projectSizedIntShiftPlan wanted (method {msOwner = owner}) docHash sourceHash base))
      | owner <- ["", "java/lang/Object", "hs/", "hs/main.Main"]]
  ++ [("wanted full identity " ++ name, refused (projectSizedIntShiftPlan different method docHash sourceHash base))
      | (name, different) <- [("unit", wanted {wwUnit = "other"}), ("module", wanted {wwModule = "Other"}),
          ("name", wanted {wwName = "other"}), ("ns", wanted {wwNs = "f"})]]

layoutAndGateChecks :: [(String, Bool)]
layoutAndGateChecks = concat
  [case project (documentFor width name [var first, var second]) of
    Left _ -> [(name ++ " layout prerequisites", False)]
    Right plan ->
      let raw value = parseJson (encodePlan value) >>= decodePlan
          gate value = plan {pAdmission = (pAdmission plan) {aGate = value}}
          changed code = plan {pCode = code}
          conversionIndex = length (takeWhile (/= OL2I) (pCode plan))
      in [(name ++ " overlapping long slots", refused (validatePlan (plan {pSlots =
            [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong, SlotDecl 6 2 TyLong]})))
         ,(name ++ " upper TOP load", refused (validatePlan (changed
            (map (\op -> if op == OLLoad 2 then OLLoad 3 else op) (pCode plan)))))
         ,(name ++ " uninitialized count", refused (validatePlan (changed (filter (/= OLStore 4) (pCode plan)))))
         ,(name ++ " uninitialized result", refused (validatePlan (changed (filter (/= OLStore 6) (pCode plan)))))
         ,(name ++ " malformed return", case reverse (pCode plan) of
            [] -> False -- Unexpected empty code must fail this control.
            _ : prefix -> refused (validatePlan (changed (reverse prefix ++ [OLdcInt 0, OIReturn]))))
         ,(name ++ " instruction cap", refused (validatePlan (changed (pCode plan ++ replicate limitMaxInstructions OIReturn))))
         ,(name ++ " label cap", refused (validatePlan (changed
            ([OLabel ("extra" ++ show i) [] | i <- [0 .. limitMaxLabels]] ++ pCode plan))))
         ,(name ++ " slot cap", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
         ,(name ++ " exact bare l2i", case parseJson (encodePlan plan) of
            Left _ -> False
            Right wire -> refused (decodePlan (alter [Key "code", Index conversionIndex] (put "extra" (JBool True)) wire)))
         ,(name ++ " count adjacency", refused (validatePlan (changed
            (take conversionIndex (pCode plan) ++ [OLdcInt 0] ++ drop conversionIndex (pCode plan)))))
         ,(name ++ " typed INT shift input", refused (validatePlan (changed
            (map (\op -> if op == OLLoad 4 then OLdcInt 1 else op) (pCode plan)))))
         ,(name ++ " unchanged caps", limitMaxSlots == 16 && limitMaxInstructions == 64 && limitMaxLabels == 16)]
         ++ [(name ++ " older/unknown gate " ++ oldGate,
              refused (validatePlan (gate oldGate)) && refused (raw (gate oldGate)))
            | oldGate <- [planGate, planGateV11, planGateV12, "native-plan-v9"]]
  | (width, name, _, _, _) <- operations]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ modelChecks ++ boundaryChecks ++ widthChecks ++ rowRefusalChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutAndGateChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("SizedIntShiftCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
