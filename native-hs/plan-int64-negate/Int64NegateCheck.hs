-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks of the pure unary gate and physical plan. Synthetic
-- documents deliberately omit the outer canonical/schema/header/semantic
-- prerequisite. They are NOT captured frontend output or a native oracle.
-- The separate fixture's raw unary shape is a recorded bet: real capture
-- and native/JAR differential remain owed, including minBound wrap.
--
-- Build with pinned GHC -Wall -Werror -hide-all-packages -package base and
-- -i paths for plan-int64-negate, plan-model, jstg-reader, jstg-lowerer and
-- worker-encoder. Run the check under the existing bounded sandbox.
module Main (main) where

import Data.Int (Int64)
import Int64Negate (projectInt64NegatePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawNegateInt64" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local, global, argument :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
  ("ns", JStr "v"), ("ord", JNum "0")]
global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawNegateInt64"), ("ns", JStr "v"), ("unit", JStr "main")]
argument = JObj [("id", local), ("reps", JArr [JStr "int64"])]

operandVar :: JVal
operandVar = JObj [("var", local)]

operandLit :: String -> JVal
operandLit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int64"), ("value", JStr digits)])]

operation :: JVal -> JVal
operation operandDoc = JObj [("e", JStr "op"), ("args", JArr [operandDoc]),
  ("op", JObj [("k", JStr "primop"), ("name", JStr "negateInt64#")]),
  ("result_reps", JArr [JStr "int64"])]

entry :: JVal -> JVal
entry operandDoc = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
      ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument]),
      ("body", operation operandDoc), ("type_reps", JArr [JStr "int64"])])]

base :: JVal
base = JObj [("bindings", JArr [entry operandVar])]

litBase :: String -> JVal
litBase digits = JObj [("bindings", JArr [entry (operandLit digits)])]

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

bindingPath, rhsPath, bodyPath, formalPath, operandPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalPath = rhsPath ++ [Key "args", Index 0]
operandPath = bodyPath ++ [Key "args", Index 0]

project :: JVal -> Either String Plan
project = projectInt64NegatePlan wanted method docHash sourceHash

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

-- Exact unary ABI: no bank 1 access and no fictitious second formal. The
-- variable case is the 17-op Int# negate shape with int64 reps; a literal
-- operand replaces the formal load at identical length (17 ops both).
expectedCode :: [Op] -> [Op]
expectedCode load =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLdcLong 0 ] ++ load ++ [ OLSub, OLStore 4 ]
  ++ [ OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("exact 17-op unary var method", accepted base
      (\plan -> pCode plan == expectedCode [OLLoad 2] && length (pCode plan) == 17))
  , ("exact 17-op unary literal method", accepted (litBase "7")
      (\plan -> pCode plan == expectedCode [OLdcLong 7] && length (pCode plan) == 17))
  , ("literal minBound edge", accepted (litBase "-9223372036854775808")
      (\plan -> pCode plan == expectedCode [OLdcLong (-9223372036854775808)]))
  , ("literal maxBound edge", accepted (litBase "9223372036854775807")
      (\plan -> pCode plan == expectedCode [OLdcLong 9223372036854775807]))
  , ("literal negative one", accepted (litBase "-1")
      (\plan -> pCode plan == expectedCode [OLdcLong (-1)]))
  , ("literal zero", accepted (litBase "0") roundTrip)
  , ("physical slots and reserved ABI", accepted base (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        && pReserved plan == exactReserved))
  , ("literal shares slots and reserved ABI", accepted (litBase "3") (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        && pReserved plan == exactReserved))
  , ("source document target and admission bindings", accepted base (\plan ->
      pDocHash plan == docHash && pSrcHash plan == sourceHash && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pWorker plan == WorkerIdent "main" "Main" "rawNegateInt64" "v"
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
  , ("encode decode validate", accepted base roundTrip)
  , ("key order is irrelevant", accepted (reverseObjects base) roundTrip)
  , ("bind group selection", accepted (JObj [("bindings", JArr
      [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry operandVar]])]])]) roundTrip)
  , ("literal bind group selection", accepted (JObj [("bindings", JArr
      [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry (operandLit "4")]])]])]) roundTrip)
  , ("consistent renamed local", accepted (changeLocal "name" (JStr "renamed")) roundTrip)
  , ("bounded local ordinal", accepted (changeLocal "ord" (JNum "2147483647")) roundTrip)
  , ("internal global ordinal selectable", accepted
      (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
  ]
  where
    changeLocal key value =
      alter (formalPath ++ [Key "id"]) (put key value)
        (alter (operandPath ++ [Key "var"]) (put key value) base)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- Unit interpretation of only the emitted arithmetic fragment over
-- unbounded Integer, reduced mod 2^64. Explicit endpoint pairs pin
-- two's-complement wrap (negation of minBound is minBound), NOT an actual
-- program's stdout.
wrapNeg :: Integer -> Integer -> Int64
wrapNeg constant x = fromInteger wrapped
  where
    modulo = (constant - x) `mod` 2 ^ (64 :: Int)
    wrapped = if modulo >= 2 ^ (63 :: Int) then modulo - 2 ^ (64 :: Int) else modulo

modelResult :: Plan -> Int64 -> Either String Int64
modelResult plan x = case drop 6 (pCode plan) of
  OLdcLong constant : OLLoad 2 : OLSub : OLStore 4 : _ -> Right (wrapNeg constant (toInteger x))
  _ -> Left "unexpected unary arithmetic fragment"

modelChecks :: [(String, Bool)]
modelChecks =
  [("signed unit model " ++ show input, accepted base (\plan -> modelResult plan input == Right result))
  | (input, result) <- samples]
  where
    samples :: [(Int64, Int64)]
    samples = [(0, 0), (1, -1), (-1, 1), (7, -7), (-9, 9),
      (minBound, minBound),
      (9223372036854775807, -9223372036854775807),
      (-9223372036854775807, 9223372036854775807),
      (9223372036854775806, -9223372036854775806)]

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("non-object document", JNull)
  , ("missing binding", JObj [("bindings", JArr [])])
  , ("non-array bindings", JObj [("bindings", entry operandVar)])
  , ("nested binding is not top level", JObj [("bindings", JArr [JObj [("body", entry operandVar)]])])
  , ("ambiguous binding", JObj [("bindings", JArr [entry operandVar, entry operandVar])])
  , ("different ordinals still ambiguous selector", JObj [("bindings", JArr
      [entry operandVar, alter [Key "binder", Key "id"] (put "ord" (JNum "1")) (entry operandVar)])])
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
  , ("duplicate formal identity", alter formalPath (duplicate "id" local) base)
  , ("duplicate operand identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") base)
  , ("no formal", alter rhsPath (put "args" (JArr [])) base)
  , ("dummy second formal", alter rhsPath (put "args" (JArr [argument, argument])) base)
  , ("different unused second formal", alter rhsPath
      (put "args" (JArr [argument, alter [Key "id"] (put "name" (JStr "unused")) argument])) base)
  , ("capture", alter rhsPath (put "free" (JArr [local])) base)
  , ("constructor rhs", alter rhsPath (put "kind" (JStr "con")) base)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "int64", JStr "int64"])) base)
  , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "int64", JStr "int64"])) base)
  , ("no op operand", alter bodyPath (put "args" (JArr [])) base)
  , ("two op operands", alter bodyPath (put "args" (JArr [operandVar, operandLit "1"])) base)
  , ("empty operand", alter operandPath (const (JObj [])) base)
  , ("literal and variable", alter operandPath (put "lit" (JObj [])) base)
  , ("operand extra key", alter operandPath (put "extra" (JBool True)) base)
  , ("operand missing ordinal", alter (operandPath ++ [Key "var"]) (dropKey "ord") base)
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "negateInt64#")) base)
  , ("foreign op", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int64"])) base)
  , ("input rewritten to binary zero-minus", alter bodyPath
      (put "op" (JObj [("k", JStr "primop"), ("name", JStr "subInt64#")])
        . put "args" (JArr [operandLit "0", operandVar])) base)
  ]
  ++ [("missing rhs " ++ key, alter rhsPath (dropKey key) base)
      | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
  ++ [("missing body " ++ key, alter bodyPath (dropKey key) base)
      | key <- ["e", "op", "args", "result_reps"]]
  ++ [("update mode " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "word64", "int32", "int8", "addr", "void"]]
  ++ [("return rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "word64", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "word64", "void"]]
  ++ [("body shape " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
  ++ [("unrelated primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["+#", "-#", "*#", "<#", "==#", "notI#", "negateDouble#", "negateInt#",
          "plusInt64#", "subInt64#", "timesInt64#", "int64ToInt#"]]
  ++ [("operand identity " ++ key, alter (operandPath ++ [Key "var"]) (put key value) base)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("ord", JNum "1"),
          ("parent", JStr "other")]]
  ++ [("wanted identity " ++ key, alter (bindingPath ++ [Key "binder", Key "id"]) (put key (JStr "other")) base)
      | key <- ["entity", "module", "name", "ns", "unit"]]
  ++ [("formal ordinal " ++ show value, alter (formalPath ++ [Key "id"]) (put "ord" value) base)
      | value <- [JStr "0", JNum "-1", JNum "01", JNum "2147483648", JNum "1.0", JNum "", JNum "\x0661"]]
  ++ [("malformed literal " ++ show digits, litBase digits)
      | digits <- ["", "-", "+1", "01", "-0", "1 ", " 1", "1.0", "1e2", "--1", "1-2",
          "9223372036854775808", "-9223372036854775809", replicate 100 '9', "\x0661"]]
  ++ [("literal type " ++ rep, JObj [("bindings", JArr [entry
        (JObj [("lit", JObj [("l", JStr "number"), ("type", JStr rep), ("value", JStr "1")])])])])
      | rep <- ["int", "word", "word64", "float", "char"]]
  ++ [("literal " ++ label, JObj [("bindings", JArr [entry value])])
      | (label, value) <-
          [("numeric JSON value", alter [Key "lit"] (put "value" (JNum "1")) (operandLit "1"))
          ,("extra field", alter [Key "lit"] (put "extra" (JBool True)) (operandLit "1"))
          ,("duplicate value", alter [Key "lit"] (duplicate "value" (JStr "2")) (operandLit "1"))
          ,("wrong tag", alter [Key "lit"] (put "l" (JStr "char")) (operandLit "1"))]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("method name " ++ show name, refused (projectInt64NegatePlan wanted (method {msName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "bnotdigits", "b\x0661", "b1\n"]]
  ++ [("bank mapping " ++ show (x, y), refused
      (projectInt64NegatePlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (1, 1), (2, 0), (5, 1), (2147483648, 1)] ]
  ++ [("bad owner", refused (projectInt64NegatePlan wanted (method {msOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("empty identity", refused (projectInt64NegatePlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("wrong namespace", refused (projectInt64NegatePlan (wanted {wwNs = "d"}) method docHash sourceHash base))
     ,("bad source hash", refused (projectInt64NegatePlan wanted method docHash "bad" base))]
  ++ [("bad document hash " ++ show hash, refused (projectInt64NegatePlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisite", False)]
  Right plan ->
    [ ("overlap refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    , ("split long refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
    , ("upper-half load refuses", refused (validatePlan (plan
        {pCode = map (\op -> if op == OLLoad 2 then OLLoad 3 else op) (pCode plan)})))
    , ("uninitialized argument refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 2) (pCode plan)})))
    , ("uninitialized result refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    ]

main :: IO ()
main = do
  let checks = positiveChecks ++ modelChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Int64NegateCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
