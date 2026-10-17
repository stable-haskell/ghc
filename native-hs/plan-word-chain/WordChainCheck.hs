-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused tests of the actual pure projector, using the pinned captured
-- binder/closure/op/operand shapes. These small synthetic documents omit the
-- outer schema/header prerequisite on purpose; they are not frontend exports
-- or a native semantic oracle. fixtures/chain/Main.hs supplies the later real
-- pinned-GHC/native/JAR differential. No generated program is executed here.
--
-- Build with pinned GHC, -Wall -Werror -hide-all-packages -package base and
-- -i paths for plan-word-chain, plan-model, jstg-reader and worker-encoder.
-- Run the resulting check under the existing bounded sandbox.
module Main (main) where

import Data.List (isInfixOf)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WordChain (projectChainWordPlan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawChainWord" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

first, second, sat, global :: JVal
first = local "x" "0"
second = local "y" "0"
sat = local "$wplanWorker_sat" "1"
global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawChainWord"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

binary :: String -> [JVal] -> JVal
binary name operands = JObj [("e", JStr "op"), ("args", JArr operands),
  ("op", JObj [("k", JStr "primop"), ("name", JStr name)]), ("result_reps", JArr [JStr "word"])]

entry :: String -> [JVal] -> JVal
entry name operands = chainEntry name operands "minusWord#" [var sat, var second]

chainEntry :: String -> [JVal] -> String -> [JVal] -> JVal
chainEntry scrutName scrutArgs tailName tailArgs = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg first, arg second]), ("body", JObj
      [("e", JStr "case"), ("scrut", binary scrutName scrutArgs), ("binder", arg sat)
      ,("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "word")])
      ,("alts", JArr [JObj [("con", JObj [("c", JStr "default")]), ("binders", JArr [])
        ,("rhs", binary tailName tailArgs)]])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document name operands = JObj [("bindings", JArr [entry name operands])]

chainDocument :: String -> [JVal] -> String -> [JVal] -> JVal
chainDocument scrutName scrutArgs tailName tailArgs = JObj [("bindings", JArr
  [chainEntry scrutName scrutArgs tailName tailArgs])]

base :: JVal
base = document "timesWord#" [var first, lit "3"]

-- Total mutations: a missing fixture path leaves the positive document
-- unchanged, so a supposed refusal case FAILS rather than silently passing.
data Step = Key String | Index Int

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

bindingPath, rhsPath, bodyPath, formalPath, operandPath, scrutPath, tailPath, caseBinderPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalPath = rhsPath ++ [Key "args", Index 0]
scrutPath = bodyPath ++ [Key "scrut"]
tailPath = bodyPath ++ [Key "alts", Index 0, Key "rhs"]
caseBinderPath = bodyPath ++ [Key "binder"]
operandPath = scrutPath ++ [Key "args", Index 0]

project :: JVal -> Either String Plan
project = projectChainWordPlan wanted method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

containsRefusal :: String -> Either String a -> Bool
containsRefusal fragment (Left why) = fragment `isInfixOf` why
containsRefusal _ (Right _) = False

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted doc predicate = case project doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

-- Pin the observable physical ABI, not just the operator name: source order,
-- 0/1 bank inputs, cat-2 local intervals, result bank0 and explicit RETURN.
expectedCode :: [Op] -> Op -> [Op] -> Op -> [Op]
expectedCode scrutLoads scrutOp tailLoads tailOp =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4 ]
  ++ scrutLoads ++ [scrutOp, OLStore 6]
  ++ tailLoads ++ [tailOp, OLStore 8]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 8, OLAStore, OLdcInt 2, OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("physical " ++ scrutName ++ " then " ++ tailName,
      accepted (chainDocument scrutName [var first, var second] tailName [var sat, var first])
        (\plan -> pCode plan == expectedCode [OLLoad 2, OLLoad 4] scrutOp [OLLoad 6, OLLoad 2] tailOp
          && length (pCode plan) == 26 && roundTrip plan))
  | (scrutName, scrutOp) <- ops, (tailName, tailOp) <- ops ]
  ++ [ ("captured multiply then subtract", accepted base
          (\plan -> pCode plan == expectedCode [OLLoad 2, OLdcLong 3] OLMul [OLLoad 6, OLLoad 4] OLSub))
     , ("captured add then multiply", accepted (chainDocument "plusWord#" [var first, var second] "timesWord#" [var sat, lit "2"])
          (\plan -> pCode plan == expectedCode [OLLoad 2, OLLoad 4] OLAdd [OLLoad 6, OLdcLong 2] OLMul))
     , ("source operand order", accepted (chainDocument "minusWord#" [var second, var first] "minusWord#" [var second, var sat])
          (\plan -> pCode plan == expectedCode [OLLoad 4, OLLoad 2] OLSub [OLLoad 4, OLLoad 6] OLSub))
     , ("same formal twice", accepted (document "plusWord#" [var first, var first])
          (\plan -> pCode plan == expectedCode [OLLoad 2, OLLoad 2] OLAdd [OLLoad 6, OLLoad 4] OLSub))
     , ("literal first", accepted (document "minusWord#" [lit "3", var second])
          (\plan -> pCode plan == expectedCode [OLdcLong 3, OLLoad 4] OLSub [OLLoad 6, OLLoad 4] OLSub))
     , ("word64 endpoints", accepted (chainDocument "plusWord#" [lit "0", lit "18446744073709551615"]
          "timesWord#" [var sat, lit "18446744073709551615"]) roundTrip)
     , ("high-bit literal wire encoding", accepted (document "plusWord#" [lit "9223372036854775808", var first])
          (\plan -> pCode plan == expectedCode [OLdcLong (-9223372036854775808), OLLoad 2] OLAdd
            [OLLoad 6, OLLoad 4] OLSub))
     , ("literal zero", accepted (document "plusWord#" [lit "0", var first]) roundTrip)
     , ("unused strict case binder still computed", accepted (chainDocument "timesWord#" [var first, lit "3"] "minusWord#" [var first, var second])
          (\plan -> pCode plan == expectedCode [OLLoad 2, OLdcLong 3] OLMul [OLLoad 2, OLLoad 4] OLSub))
     , ("slots admission and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong, SlotDecl 8 2 TyLong]
          && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pWorker plan == WorkerIdent "main" "Main" "rawChainWord" "v"
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     , ("bind group", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("binds", JArr [entry "timesWord#" [var first, lit "3"]])]])]) roundTrip)
     , ("same short name distinct formal ordinals", accepted sameName roundTrip)
     , ("case binder same short name distinct ordinal", accepted sameSatName
          (\plan -> pCode plan == expectedCode [OLLoad 2, OLdcLong 3] OLMul [OLLoad 6, OLLoad 4] OLSub))
     , ("global ordinal preserved at selection", accepted
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
     ]
  where
    ops = [("plusWord#", OLAdd), ("minusWord#", OLSub), ("timesWord#", OLMul)]
    sameName = alter (rhsPath ++ [Key "args", Index 1, Key "id"]) (const (local "x" "1"))
      (alter (tailPath ++ [Key "args", Index 1, Key "var"]) (const (local "x" "1")) base)
    sameSatName = alter (caseBinderPath ++ [Key "id"]) (const (local "x" "1"))
      (alter (tailPath ++ [Key "args", Index 0, Key "var"]) (const (local "x" "1")) base)

-- Inspect only this emitted two-operation fragment. This is a unit model,
-- not JVM/native execution: actual fresh native/JAR differential stays owed.
-- Integer arithmetic wraps at 64 bits, independently of the long opcodes.
mask :: Integer -> Integer
mask value = value `mod` 18446744073709551616

modelResult :: Plan -> Integer -> Integer -> Either String Integer
modelResult plan x y = case drop 11 (pCode plan) of
  sl : sr : sop : OLStore 6 : tl : tr : top : OLStore 8 : _ -> do
    a <- leaf Nothing sl
    b <- leaf Nothing sr
    intermediate <- apply sop a b
    c <- leaf (Just intermediate) tl
    d <- leaf (Just intermediate) tr
    apply top c d
  _ -> Left "unexpected chain fragment"
  where
    leaf _ (OLLoad 2) = Right x
    leaf _ (OLLoad 4) = Right y
    leaf (Just value) (OLLoad 6) = Right value
    leaf _ (OLdcLong value) = Right (toInteger value `mod` 18446744073709551616)
    leaf _ _ = Left "out-of-scope chain leaf"
    apply OLAdd a b = Right (mask (a + b))
    apply OLSub a b = Right (mask (a - b))
    apply OLMul a b = Right (mask (a * b))
    apply _ _ _ = Left "unexpected chain operation"

modelChecks :: [(String, Bool)]
modelChecks =
  [ ("model " ++ scrutName ++ "/" ++ tailName ++ " " ++ show (x, y),
      accepted (chainDocument scrutName [var first, var second] tailName [var sat, var first])
        (\plan -> modelResult plan x y == Right (tailFunction (scrutFunction x y) x)))
  | (scrutName, scrutFunction) <- functions, (tailName, tailFunction) <- functions, (x, y) <- samples ]
  where
    functions :: [(String, Integer -> Integer -> Integer)]
    functions = [("plusWord#", add), ("minusWord#", sub), ("timesWord#", mul)]
      where
        add a b = mask (a + b)
        sub a b = mask (a - b)
        mul a b = mask (a * b)
    samples :: [(Integer, Integer)]
    samples = [(7, 2), (2, 7), (7, 7), (0, 0), (0, 1), (1, 0),
      (18446744073709551615, 1), (1, 18446744073709551615),
      (18446744073709551615, 18446744073709551615), (9223372036854775808, 9223372036854775808),
      (9223372036854775808, 1), (0, 18446744073709551615)]

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("no top-level binding", JObj [("bindings", JArr [])])
  , ("ambiguous top-level binding", JObj [("bindings", JArr
      [entry "minusWord#" [var first, var second], entry "plusWord#" [var first, var second]])])
  , ("nested binding cannot select", JObj [("bindings", JArr
      [JObj [("body", entry "minusWord#" [var first, var second])]])])
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
  , ("duplicate identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
  , ("unknown identity field", alter (operandPath ++ [Key "var"]) (put "parent" (JStr "decoy")) base)
  , ("duplicate formal identities", alter (rhsPath ++ [Key "args", Index 1]) (const (arg first)) base)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") base)
  , ("formal ordinal string", alter (formalPath ++ [Key "id"]) (put "ord" (JStr "0")) base)
  , ("operand ordinal missing", alter (operandPath ++ [Key "var"]) (dropKey "ord") base)
  , ("fully qualified operand decoy", alter (operandPath ++ [Key "var"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("operand has var and lit", alter operandPath (put "lit" (JObj [])) base)
  , ("operand has extra field", alter operandPath (put "extra" (JBool True)) base)
  , ("empty operand", alter operandPath (const (JObj [])) base)
  , ("missing operation", alter scrutPath (dropKey "op") base)
  , ("duplicate operation field", alter (scrutPath ++ [Key "op"]) (duplicate "name" (JStr "plusWord#")) base)
  , ("non-primop", alter (scrutPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("one operation argument", alter scrutPath (put "args" (JArr [var first])) base)
  , ("three operation arguments", alter scrutPath (put "args" (JArr [var first, var second, lit "1"])) base)
  , ("one formal", alter rhsPath (put "args" (JArr [arg first])) base)
  , ("three formals", alter rhsPath (put "args" (JArr [arg first, arg second, arg (local "z" "0")])) base)
  , ("capture", alter rhsPath (put "free" (JArr [first])) base)
  , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) base)
  , ("missing update", alter rhsPath (dropKey "update") base)
  , ("malformed update", alter rhsPath (put "update" (JBool True)) base)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word"])) base)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "word", JStr "word"])) base)
  , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
  , ("multi-rep op result", alter scrutPath (put "result_reps" (JArr [JStr "word", JStr "word"])) base)
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
  ]
  ++ [("operand identity " ++ name, alter (operandPath ++ [Key "var"]) (put name value) base)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("wanted binding " ++ name, alter (bindingPath ++ [Key "binder", Key "id"]) (put name (JStr "other")) base)
      | name <- ["unit", "module", "name", "ns", "entity"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "int32", "int64", "addr", "void"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "int64", "void"]]
  ++ [("op result rep " ++ rep, alter scrutPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "int64", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["op", "let", "app", "lit", "let-no-escape", "tick"]]
  ++ [("unsupported op " ++ operation, alter (scrutPath ++ [Key "op"]) (put "name" (JStr operation)) base)
      | operation <- ["+#", "==#", "quotInt#", "uncheckedShiftL#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("malformed literal " ++ show digits, document "plusWord#" [var first, lit digits])
      | digits <- ["", "-", "+1", "01", "-0", "1 ", " 1", "1.0", "1e2", "--1", "1-2",
          "18446744073709551616", "184467440737095516150", replicate 100 '9', "\x0661"]]
  ++ [("literal type " ++ rep, document "plusWord#" [var first,
        alter [Key "lit"] (put "type" (JStr rep)) (lit "1")])
      | rep <- ["int", "int64", "float", "char"]]
  ++ [("literal " ++ label, document "plusWord#" [var first, value])
      | (label, value) <-
          [("numeric JSON value", alter [Key "lit"] (put "value" (JNum "1")) (lit "1"))
          ,("extra field", alter [Key "lit"] (put "extra" (JBool True)) (lit "1"))
          ,("duplicate value", alter [Key "lit"] (duplicate "value" (JStr "2")) (lit "1"))
          ,("wrong tag", alter [Key "lit"] (put "l" (JStr "char")) (lit "1"))]]

scopeChecks :: [(String, Bool)]
scopeChecks = [(name, refused (project changed)) | (name, changed) <- scopeDocuments]

scopeDocuments :: [(String, JVal)]
scopeDocuments =
  [ ("scrutinee cannot see case binder", alter operandPath (const (var sat)) base)
  , ("case binder aliases first formal", alter caseBinderPath (const (arg first)) base)
  , ("case binder aliases second formal", alter caseBinderPath (const (arg second)) base)
  , ("qualified case binder", alter (caseBinderPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("case binder ordinal missing", alter (caseBinderPath ++ [Key "id"]) (dropKey "ord") base)
  , ("case binder ordinal malformed", alter (caseBinderPath ++ [Key "id"]) (put "ord" (JStr "1")) base)
  , ("case binder zero width", alter caseBinderPath (put "reps" (JArr [])) base)
  , ("case binder lifted", alter caseBinderPath (put "reps" (JArr [JStr "lifted"])) base)
  , ("case binder multi rep", alter caseBinderPath (put "reps" (JArr [JStr "word", JStr "word"])) base)
  , ("alt type is not primitive", alter (bodyPath ++ [Key "alt_type"]) (put "t" (JStr "alg")) base)
  , ("alt type is not word", alter (bodyPath ++ [Key "alt_type"]) (put "rep" (JStr "int")) base)
  , ("missing alternative", alter bodyPath (put "alts" (JArr [])) base)
  , ("extra alternative", alter (bodyPath ++ [Key "alts"]) (\value -> case value of
      JArr [only] -> JArr [only, only]
      _ -> value) base)
  , ("alternative binds a variable", alter (bodyPath ++ [Key "alts", Index 0]) (put "binders" (JArr [arg (local "other" "0")])) base)
  , ("alternative is not DEFAULT", alter (bodyPath ++ [Key "alts", Index 0, Key "con"]) (put "c" (JStr "lit")) base)
  , ("duplicate case binder field", alter caseBinderPath (duplicate "id" sat) base)
  , ("tail unknown reference", alter (tailPath ++ [Key "args", Index 0]) (const (var (local "future" "0"))) base)
  , ("tail near-match case ordinal", alter (tailPath ++ [Key "args", Index 0, Key "var"]) (put "ord" (JNum "0")) base)
  , ("tail missing case ordinal", alter (tailPath ++ [Key "args", Index 0, Key "var"]) (dropKey "ord") base)
  , ("tail one argument", alter tailPath (put "args" (JArr [var sat])) base)
  , ("tail wrong result rep", alter tailPath (put "result_reps" (JArr [JStr "int"])) base)
  , ("tail bad literal", alter (tailPath ++ [Key "args", Index 1]) (const (lit "01")) base)
  , ("tail is not a primop", alter (tailPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("case binder unknown identity field", alter (caseBinderPath ++ [Key "id"]) (put "parent" (JStr "other")) base)
  , ("DEFAULT constructor has extra fields", alter (bodyPath ++ [Key "alts", Index 0, Key "con"])
      (put "id" sat) base)
  , ("complete direct arithmetic lane", alter bodyPath (const (binary "minusWord#" [var first, var second])) base)
  , ("complete direct predicate lane", alter bodyPath (const (predicate "gtWord#" [var first, var second])) base)
  ]
  ++ [("two-arm case over " ++ name, alter bodyPath (const (twoArmCase name)) base)
      | name <- ["plusWord#", "minusWord#", "timesWord#"]]
  ++ [("scrut shape " ++ tag, alter scrutPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "app", "lit"]]
  ++ [("tail shape " ++ tag, alter tailPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "app", "lit"]]
  ++ [("tail op " ++ name, alter (tailPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["<#", "<=#", ">#", ">=#", "==#", "/=#", "+#", "quotInt#"]]
  ++ [("tail case identity " ++ name, alter (tailPath ++ [Key "args", Index 0, Key "var"]) (put name value) base)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "2")]]

-- A Word# comparison returns Int#, so it can never satisfy this lane's
-- word-result gate; it is refused, not rewritten.
predicate :: String -> [JVal] -> JVal
predicate name operands = JObj [("e", JStr "op"), ("args", JArr operands),
  ("op", JObj [("k", JStr "primop"), ("name", JStr name)]), ("result_reps", JArr [JStr "int"])]

-- Complete two-arm shapes over a Word# scrutinee: neither the extra arm nor
-- any arm body belongs to this single-DEFAULT lane.
twoArmCase :: String -> JVal
twoArmCase name = JObj
  [("e", JStr "case"), ("scrut", binary name [var first, var second]), ("binder", arg sat)
  ,("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "word")])
  ,("alts", JArr
      [JObj [("con", JObj [("c", JStr "default")]), ("binders", JArr [])
        ,("rhs", binary "plusWord#" [var first, var second])]
      ,JObj [("con", JObj [("c", JStr "lit"),
          ("lit", JObj [("l", JStr "number"), ("type", JStr "word"), ("value", JStr "1")])])
        ,("binders", JArr []), ("rhs", binary "minusWord#" [var first, var second])]])]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [ ("bank mapping " ++ show (x, y), refused
      (projectChainWordPlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2147483648, 1)] ]
  ++ [("bad doc hash " ++ show hash, refused
        (projectChainWordPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectChainWordPlan wanted method docHash "not-a-hash" base))
     ,("bad method name", refused (projectChainWordPlan wanted (method {msName = "bnotdigits"}) docHash sourceHash base))
     ,("bad owner shape", refused (projectChainWordPlan wanted (method {msOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("unknown namespace", refused (projectChainWordPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused (projectChainWordPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("direct op diagnostic", containsRefusal "not the one strict case" (project (alter bodyPath (put "e" (JStr "op")) base)))
     ]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisites", False)]
  Right plan ->
    [ ("overlap refuses", refused (validatePlan (plan
        {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong, SlotDecl 6 2 TyLong, SlotDecl 8 2 TyLong]})))
    , ("slot limit refuses", refused (validatePlan (plan
        {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    , ("category-two split refuses", refused (validatePlan (plan
        {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong, SlotDecl 8 2 TyLong]})))
    , ("upper-half local load refuses", refused (validatePlan (plan
        {pCode = map (\operation -> if operation == OLLoad 2 then OLLoad 3 else operation) (pCode plan)})))
    , ("uninitialized intermediate refuses", refused (validatePlan (plan
        {pCode = filter (/= OLStore 6) (pCode plan)})))
    , ("uninitialized final result refuses", refused (validatePlan (plan
        {pCode = filter (/= OLStore 8) (pCode plan)})))
    , ("instruction limit refuses", refused (validatePlan (plan
        {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    ]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ scopeChecks ++ modelChecks ++ parameterChecks ++ layoutChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("WordChainCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
