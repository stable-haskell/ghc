-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks of the pure sized-negate gate and physical plan.
-- Synthetic documents deliberately omit the outer canonical/schema/header/
-- semantic prerequisite. They are NOT captured frontend output or a native
-- oracle. The separate per-width fixtures' raw unary shapes are recorded
-- bets: real capture and native/JAR differential remain owed, including
-- minBound wrap per width.
--
-- Build with pinned GHC -Wall -Werror -hide-all-packages -package base and
-- -i paths for plan-sized-int-negate, plan-model, jstg-reader, jstg-lowerer
-- and worker-encoder. Run the check under the existing bounded sandbox.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Int (Int64)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import SizedIntNegate (projectSizedIntNegatePlan)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

data Lane = Lane
  { laneLabel :: String
  , laneWorker :: String
  , laneOpName :: String
  , laneRep :: String
  , laneBits :: Int
  , laneShift :: Integer
  }

lanes :: [Lane]
lanes =
  [ Lane "negate-int8" "rawNegateInt8" "negateInt8#" "int8" 8 56
  , Lane "negate-int16" "rawNegateInt16" "negateInt16#" "int16" 16 48
  , Lane "negate-int32" "rawNegateInt32" "negateInt32#" "int32" 32 32
  ]

workerFor :: Lane -> WantedWorker
workerFor lane = WantedWorker "main" "Main" (laneWorker lane) "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash :: String
docHash = replicate 64 'a'

sourceHash :: String
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [ ("entity", JStr "binding"), ("name", JStr name)
  , ("ns", JStr "v"), ("ord", JNum ordinal)
  ]

formalA :: JVal
formalA = local "x" "0"

globalFor :: Lane -> JVal
globalFor lane = JObj
  [ ("entity", JStr "binding"), ("module", JStr "Main")
  , ("name", JStr (laneWorker lane)), ("ns", JStr "v")
  , ("unit", JStr "main")
  ]

var :: JVal -> JVal
var identity = JObj [("var", identity)]

argFor :: Lane -> JVal -> JVal
argFor lane identity = JObj
  [("id", identity), ("reps", JArr [JStr (laneRep lane)])]

entryFor :: Lane -> String -> String -> String -> [JVal] -> JVal
entryFor lane opKind opName rawRep operands = JObj
  [ ("binder", JObj
      [("exported", JBool True), ("id", globalFor lane), ("reps", JArr [JStr "lifted"])])
  , ("rhs", JObj
      [ ("args", JArr [argFor lane formalA])
      , ("body", JObj
          [ ("args", JArr operands), ("e", JStr "op")
          , ("op", JObj [("k", JStr opKind), ("name", JStr opName)])
          , ("result_reps", JArr [JStr rawRep])
          ])
      , ("ccs", JStr "dont-care"), ("free", JArr [])
      , ("kind", JStr "closure"), ("update", JStr "reentrant")
      , ("type_reps", JArr [JStr rawRep])
      ])
  ]

documentFor :: Lane -> String -> String -> String -> [JVal] -> JVal
documentFor lane opKind opName rawRep operands = JObj
  [("bindings", JArr [entryFor lane opKind opName rawRep operands])]

document :: Lane -> JVal
document lane = documentFor lane "primop" (laneOpName lane) (laneRep lane) [var formalA]

project :: Lane -> JVal -> Either String Plan
project lane = projectSizedIntNegatePlan (workerFor lane) method docHash sourceHash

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

-- Exact unary ABI: the sole argument arrives on w[0] in slot 2, the
-- wrapped 0-x result is narrowed to the lane width in slot 4, and the
-- Fiber status-2/RETURN2 leg writes w[0]. Both legs spell 21 ops.
expectedCode :: Lane -> [Op]
expectedCode lane =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLdcLong 0, OLLoad 2, OLSub
  , OLdcInt (laneShift lane), OLShl
  , OLdcInt (laneShift lane), OLShr, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
  ]

positiveChecks :: [(String, Bool)]
positiveChecks = concatMap checks lanes
  where
    checks :: Lane -> [(String, Bool)]
    checks lane =
      [ ("exact 21-op unary method " ++ laneLabel lane, accepted lane (document lane)
          (\plan -> pCode plan == expectedCode lane && length (pCode plan) == 21))
      , ("physical slots and reserved ABI " ++ laneLabel lane, accepted lane (document lane)
          (\plan -> pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
            && pReserved plan == exactReserved))
      , ("source document target and v1.2 admission " ++ laneLabel lane, accepted lane (document lane)
          (\plan -> pDocHash plan == docHash && pSrcHash plan == sourceHash
            && pMethod plan == MethodRef "hs/main/Main" "b7"
            && pWorker plan == WorkerIdent "main" "Main" (laneWorker lane) "v"
            && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV12))
      , ("encode decode validate " ++ laneLabel lane, accepted lane (document lane) roundTrip)
      , ("key order is irrelevant " ++ laneLabel lane,
          accepted lane (reverseObjects (document lane)) roundTrip)
      , ("bind group selection " ++ laneLabel lane, accepted lane (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False),
            ("binds", JArr [entryFor lane "primop" (laneOpName lane) (laneRep lane) [var formalA]])]])]) roundTrip)
      , ("consistent renamed local " ++ laneLabel lane, accepted lane renamed roundTrip)
      , ("bounded local ordinal " ++ laneLabel lane, accepted lane bounded roundTrip)
      , ("internal global ordinal selectable " ++ laneLabel lane, accepted lane
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) (document lane)) roundTrip)
      ]
      where
        renamed = alter (formalPath ++ [Key "id"]) (put "name" (JStr "renamed"))
          (alter (operandPath ++ [Key "var"]) (put "name" (JStr "renamed")) (document lane))
        bounded = alter (formalPath ++ [Key "id"]) (put "ord" (JNum "2147483647"))
          (alter (operandPath ++ [Key "var"]) (put "ord" (JNum "2147483647")) (document lane))

data Step = Key String | Index Int

-- A wrong mutation path leaves the admitted fixture unchanged, causing its
-- refusal assertion to fail rather than silently manufacturing a negative.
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

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

bindingPath :: [Step]
bindingPath = [Key "bindings", Index 0]

rhsPath :: [Step]
rhsPath = bindingPath ++ [Key "rhs"]

bodyPath :: [Step]
bodyPath = rhsPath ++ [Key "body"]

formalPath :: [Step]
formalPath = rhsPath ++ [Key "args", Index 0]

operandPath :: [Step]
operandPath = bodyPath ++ [Key "args", Index 0]

-- Unit interpretation of only the emitted arithmetic fragment: 64-bit
-- wrapped @0 - x@ reduced modulo the lane width with sign extension.
-- Explicit endpoint pairs pin two's-complement wrap per width (negation
-- of minBound is minBound), NOT an actual program's stdout.
signedResult :: Int -> Integer -> Int64
signedResult bits value = fromInteger narrowed
  where
    modulus = 2 ^ bits
    unsigned = value `mod` modulus
    sign = 2 ^ (bits - 1)
    narrowed = if unsigned >= sign then unsigned - modulus else unsigned

modelResult :: Lane -> Plan -> Int64 -> Either String Int64
modelResult lane plan x = case drop 6 (pCode plan) of
  OLdcLong 0 : OLLoad 2 : OLSub : OLdcInt first : OLShl : OLdcInt second : OLShr : OLStore 4 : _
    | first == laneShift lane && second == laneShift lane ->
        Right (let s = fromInteger (laneShift lane) :: Int in ((0 - x) `shiftL` s) `shiftR` s)
  _ -> Left "unexpected sized-negate arithmetic fragment"

modelSamples :: Lane -> [(Int64, Int64)]
modelSamples lane =
  [(input, signedResult (laneBits lane) (0 - toInteger input)) | input <- inputs]
  where
    inputs :: [Int64]
    inputs =
      [ 0, 1, -1, 7, -9
      , fromInteger maximumValue, fromInteger minimumValue
      , fromInteger (maximumValue - 1), fromInteger (minimumValue + 1)
      ]
    maximumValue = 2 ^ (laneBits lane - 1) - 1
    minimumValue = negate (2 ^ (laneBits lane - 1))

modelChecks :: [(String, Bool)]
modelChecks =
  [("signed unit model " ++ laneLabel lane ++ " " ++ show input,
    accepted lane (document lane) (\plan -> modelResult lane plan input == Right result))
  | lane <- lanes, (input, result) <- modelSamples lane]
  ++ [(laneLabel lane ++ ": model detects removed signed narrowing",
      accepted lane (document lane) (\plan ->
        let shift = laneShift lane
            mutated = plan {pCode = filter (`notElem` [OLdcInt shift, OLShl, OLShr]) (pCode plan)}
            input = fromInteger (2 ^ (laneBits lane - 1) - 1) :: Int64
        in case modelResult lane mutated input of
             Right observed -> observed /= signedResult (laneBits lane) (0 - toInteger input)
             Left _ -> True) | lane <- lanes]

negativeDocuments :: Lane -> [(String, JVal)]
negativeDocuments lane =
  let base = document lane
  in [ ("non-object document", JNull)
     , ("missing binding", JObj [("bindings", JArr [])])
     , ("ambiguous binding", JObj [("bindings", JArr [entryFor lane "primop" (laneOpName lane) (laneRep lane) [var formalA],
          entryFor lane "primop" (laneOpName lane) (laneRep lane) [var formalA]])])
     , ("duplicate document key", duplicate "bindings" (JArr []) base)
     , ("formal is qualified", alter (formalPath ++ [Key "id"])
         (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
     , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") base)
     , ("no formal", alter rhsPath (put "args" (JArr [])) base)
     , ("dummy second formal", alter rhsPath
         (put "args" (JArr [JObj [("id", formalA), ("reps", JArr [JStr (laneRep lane)])],
           JObj [("id", formalA), ("reps", JArr [JStr (laneRep lane)])]])) base)
     , ("capture", alter rhsPath (put "free" (JArr [formalA])) base)
     , ("constructor rhs", alter rhsPath (put "kind" (JStr "con")) base)
     , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
     , ("no op operand", alter bodyPath (put "args" (JArr [])) base)
     , ("two op operands", alter bodyPath (put "args" (JArr [var formalA, var formalA])) base)
     , ("empty operand", alter operandPath (const (JObj [])) base)
     , ("literal operand refused", alter operandPath (const (JObj [("lit", JObj
         [("l", JStr "number"), ("type", JStr (laneRep lane)), ("value", JStr "1")])])) base)
     , ("operand extra key", alter operandPath (put "extra" (JBool True)) base)
     , ("foreign op", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
     , ("top binder raw rep", alter (bindingPath ++ [Key "binder"])
         (put "reps" (JArr [JStr (laneRep lane)])) base)
     ]
     ++ [("missing rhs " ++ key, alter rhsPath (dropKey key) base)
         | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
     ++ [("missing body " ++ key, alter bodyPath (dropKey key) base)
         | key <- ["e", "op", "args", "result_reps"]]
     ++ [("update mode " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
         | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
     ++ [("formal rep " ++ repName, alter formalPath (put "reps" (JArr [JStr repName])) base)
         | repName <- ["lifted", "int", "word", "word8", "int16", "int32", "int64", "addr", "void"]
         , repName /= laneRep lane]
     ++ [("return rep " ++ repName, alter rhsPath (put "type_reps" (JArr [JStr repName])) base)
         | repName <- ["lifted", "int", "word", "word8", "int64", "void"]]
     ++ [("op result rep " ++ repName, alter bodyPath (put "result_reps" (JArr [JStr repName])) base)
         | repName <- ["lifted", "int", "word", "word8", "int64", "void"]]
     ++ [("body shape " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
         | tag <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
     ++ [("unrelated primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
         | name <- ["+#", "-#", "negateInt#", "negateInt64#", "negateInt8#", "negateInt16#",
             "negateInt32#", "plusInt8#", "subInt16#", "timesInt32#", "narrow8Int#",
             "notI#", "intToInt8#", "uncheckedShiftLInt8#"]
         , name /= laneOpName lane]
     ++ [("operand identity " ++ key, alter (operandPath ++ [Key "var"]) (put key value) base)
         | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
             ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("ord", JNum "1"),
             ("parent", JStr "other")]]
     ++ [("formal ordinal " ++ show value, alter (formalPath ++ [Key "id"]) (put "ord" value) base)
         | value <- [JStr "0", JNum "-1", JNum "01", JNum "2147483648", JNum "1.0", JNum "", JNum "\x0661"]]

negativeChecks :: [(String, Bool)]
negativeChecks =
  [(label ++ " " ++ laneLabel lane, refused (project lane candidate))
  | lane <- lanes, (label, candidate) <- negativeDocuments lane]
  ++ [("cross-width op refused " ++ laneLabel lane ++ " runs " ++ other,
      refused (project lane (documentFor lane "primop" other (laneRep lane) [var formalA])))
  | lane <- lanes, other <- ["negateInt8#", "negateInt16#", "negateInt32#"], other /= laneOpName lane]
  ++ [("cross-width rep refused " ++ laneLabel lane ++ " as " ++ repName,
      refused (project lane (documentFor lane "primop" (laneOpName lane) repName [var formalA])))
  | lane <- lanes, repName <- ["int8", "int16", "int32"], repName /= laneRep lane]

parameterChecks :: [(String, Bool)]
parameterChecks = concatMap checks lanes
  where
    checks :: Lane -> [(String, Bool)]
    checks lane =
      [("method name " ++ laneLabel lane ++ " " ++ show name, refused
        (projectSizedIntNegatePlan (workerFor lane) (method {msName = name}) docHash sourceHash (document lane)))
      | name <- ["", "b", "b-1", "bnotdigits", "b\x0661", "b1\n"]]
      ++ [("bank mapping " ++ laneLabel lane ++ " " ++ show (x, y), refused
        (projectSizedIntNegatePlan (workerFor lane) (method {msBankX = x, msBankY = y})
          docHash sourceHash (document lane)))
      | (x, y) <- [(-1, 1), (1, 1), (2, 0), (5, 1), (2147483648, 1)]]
      ++ [("bad owner " ++ laneLabel lane, refused
        (projectSizedIntNegatePlan (workerFor lane) (method {msOwner = "java/lang/Object"})
          docHash sourceHash (document lane)))
      , ("empty identity " ++ laneLabel lane, refused
        (projectSizedIntNegatePlan ((workerFor lane) {wwName = ""}) method docHash sourceHash (document lane)))
      , ("wrong namespace " ++ laneLabel lane, refused
        (projectSizedIntNegatePlan ((workerFor lane) {wwNs = "d"}) method docHash sourceHash (document lane)))
      , ("bad source hash " ++ laneLabel lane, refused
        (projectSizedIntNegatePlan (workerFor lane) method docHash "bad" (document lane)))]
      ++ [("bad document hash " ++ laneLabel lane ++ " " ++ show hash, refused
        (projectSizedIntNegatePlan (workerFor lane) method hash sourceHash (document lane)))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]

layoutChecks :: [(String, Bool)]
layoutChecks = concatMap checks lanes
  where
    checks :: Lane -> [(String, Bool)]
    checks lane = case project lane (document lane) of
      Left _ -> [(laneLabel lane ++ " layout prerequisite", False)]
      Right plan ->
        [ (laneLabel lane ++ " overlap refuses", refused (validatePlan (plan
            {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
        , (laneLabel lane ++ " split long refuses", refused (validatePlan (plan
            {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
        , (laneLabel lane ++ " upper-half load refuses", refused (validatePlan (plan
            {pCode = map (\op -> if op == OLLoad 2 then OLLoad 3 else op) (pCode plan)})))
        , (laneLabel lane ++ " uninitialized argument refuses", refused (validatePlan (plan
            {pCode = filter (/= OLStore 2) (pCode plan)})))
        , (laneLabel lane ++ " uninitialized result refuses", refused (validatePlan (plan
            {pCode = filter (/= OLStore 4) (pCode plan)})))
        , (laneLabel lane ++ " wrong narrow count refuses", refused (validatePlan (plan
            {pCode = map (\op -> if op == OLdcInt (laneShift lane) then OLdcInt 64 else op) (pCode plan)})))
        ]

main :: IO ()
main = do
  let checks = positiveChecks ++ modelChecks ++ negativeChecks ++ parameterChecks ++ layoutChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("SizedIntNegateCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
