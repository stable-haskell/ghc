-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused additive route checks. These small JSON/typed-AST fixtures are
-- synthetic; readAstDoc is decoding, not FullValidation or producer proof.
-- Production must supply the SAME bounded, fully validated original document
-- and source hashes to both classifier inputs. Deliberately conflicting
-- typed/raw pairs below test fail-closed ambiguity, not valid source behavior.
--
-- Requires the shared PlanRoute FP-negate typed-outcome addition. This file
-- does not implement a substitute route or change any admission/legacy lane.
-- Build with the existing strict native-plan-route-check import closure,
-- plus plan-fp-negate and this directory; base only. All Haskell compilation,
-- checker execution, capture and native/JAR acceptance are currently UNRUN.
module Main (main) where

import FpNegate (projectFpNegatePlan)
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "worker" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj [("entity", JStr "binding"), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum ordinal)]
global :: JVal
global = JObj [("entity", JStr "binding"), ("unit", JStr "main"),
  ("module", JStr "Main"), ("name", JStr "worker"), ("ns", JStr "v")]

-- The complete AST-reader envelope permits an unchanged paired typed/raw
-- input. Opaque header placeholders do NOT claim schema/profile admission.
document :: String -> String -> Int -> JVal
document rep op arity = JObj
  [("format", JStr "jstg"), ("version", JStr "2.2-draft")
  ,("module", JObj [("unit", JStr "main"), ("name", JStr "Main")])
  ,("interface", JNull), ("opt", JStr "O1"), ("opt_flags", JArr [])
  ,("producer", JNull), ("profile", JNull), ("requires", JArr [])
  ,("constructors", JArr []), ("tycons", JArr []), ("externals", JArr [])
  ,("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False),
      ("binds", JArr [JObj [("binder", JObj [("id", global),
          ("reps", JArr [JStr "lifted"]), ("exported", JBool True)])
        ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant")
          ,("ccs", JStr "dont-care"), ("free", JArr [])
          ,("args", JArr [JObj [("id", identity), ("reps", JArr [JStr rep])] | identity <- identities])
          ,("type_reps", JArr [JStr rep])
          ,("body", JObj [("e", JStr "op"), ("op", JObj [("k", JStr "primop"), ("name", JStr op)])
            ,("args", JArr [JObj [("var", identity)] | identity <- identities])
            ,("result_reps", JArr [JStr rep])])])]])]])]
  where identities = take arity [local "x" "0", local "y" "1"]

route :: MethodSpec -> JVal -> Either String LaneVerdict
route target raw = do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc wanted target docHash sourceHash ast raw)
unique :: (Plan -> Bool) -> Either String LaneVerdict -> Bool
unique test (Right (UniqueAdmitted plan)) = validatePlan plan == Right () && test plan
unique _ _ = False
outside :: Either String LaneVerdict -> Bool
outside (Right OutsideNativeIR) = True
outside _ = False
refused :: Either String LaneVerdict -> Bool
refused (Left _) = True -- Reader failure is a refusal; never classify raw as fallback.
refused value = outside value
sameVerdict :: LaneVerdict -> LaneVerdict -> Bool
sameVerdict OutsideNativeIR OutsideNativeIR = True
sameVerdict (UniqueAdmitted first) (UniqueAdmitted second) = first == second
sameVerdict AmbiguousLanes AmbiguousLanes = True
sameVerdict LaneLowerRefused LaneLowerRefused = True
sameVerdict _ _ = False

-- Change one explicit JSON path. A missing key or wrong shape is an error,
-- rather than an ineffective mutant silently retaining its original input.
data Step = Key String | At Int
alter :: [Step] -> (JVal -> JVal) -> JVal -> Either String JVal
alter [] change value = Right (change value)
alter (Key name : rest) change (JObj fields) = do
  unlessOne [() | (key, _) <- fields, key == name]
  JObj <$> mapM (\(key, value) -> if key == name
    then (\new -> (key, new)) <$> alter rest change value else Right (key, value)) fields
  where
    unlessOne [_] = Right ()
    unlessOne _ = Left "mutant key missing/duplicated"
alter (At index : rest) change (JArr values)
  | index >= 0 && index < length values = JArr <$> mapM update (zip [0 ..] values)
  where update (position, value) = if position == index then alter rest change value else Right value
alter _ _ _ = Left "mutant path shape differs"

rhsPath, bodyPath, formalPath, operandPath :: [Step]
rhsPath = [Key "bindings", At 0, Key "binds", At 0, Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalPath = rhsPath ++ [Key "args", At 0, Key "id"]
operandPath = bodyPath ++ [Key "args", At 0, Key "var"]
mutated :: [Step] -> (JVal -> JVal) -> JVal -> Bool
mutated path change raw = case alter path change raw of
  Right changed -> refused (route method changed)
  Left _ -> False

directChecks :: [(String, Bool)]
directChecks = concat
  [ [(rep ++ " unique exact producer plan", case readAstDoc raw of
        Right ast -> unique (\plan -> projectFpNegatePlan wanted method docHash sourceHash ast == Right plan) (route method raw)
        Left _ -> False)
    ,(rep ++ " physical gate and transport", unique (\plan ->
        aGate (pAdmission plan) == planGateV11
        && pWorker plan == WorkerIdent "main" "Main" "worker" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        && length (pCode plan) == size
        && drop (size - 7) (pCode plan) == [OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]
        && (parseJson (encodePlan plan) >>= decodePlan) == Right plan) (route method raw))
    ,(rep ++ " legacy raw-only path stays outside", case classifyWorker wanted method docHash sourceHash raw of
        OutsideNativeIR -> True; _ -> False)
    ,(rep ++ " no typed admission means no new raw-only interpretation", case readAstDoc raw of
        Right ast -> outside (Right (classifyWorkerDoc wanted method docHash sourceHash (ast {astItems = []}) raw))
        Left _ -> False)]
  | (rep, name, size) <- [("float", "negateFloat#", 19), ("double", "negateDouble#", 17)]
  , let raw = document rep name 1]

legacyChecks :: [(String, Bool)]
legacyChecks =
  [("unchanged legacy " ++ name, case readAstDoc raw of
      Right ast -> let old = classifyWorker wanted method docHash sourceHash raw
                       current = classifyWorkerDoc wanted method docHash sourceHash ast raw
        in unique (\_ -> True) (Right old) && sameVerdict old current
      Left _ -> False)
  | (rep, name, arity) <- [("int", "-#", 2), ("word", "plusWord#", 2),
      ("float", "plusFloat#", 2), ("double", "+##", 2), ("int", "negateInt#", 1)]
  , let raw = document rep name arity]

refusalChecks :: [(String, Bool)]
refusalChecks = concat
  [ [(rep ++ " wrong original op", mutated (bodyPath ++ [Key "op", Key "name"]) (const (JStr other)) raw)
    ,(rep ++ " result rep", mutated (bodyPath ++ [Key "result_reps"]) (const (JArr [JStr "word"])) raw)
    ,(rep ++ " formal rep", mutated (rhsPath ++ [Key "args", At 0, Key "reps"]) (const (JArr [JStr "int"])) raw)
    ,(rep ++ " closure rep", mutated (rhsPath ++ [Key "type_reps"]) (const (JArr [JStr "word"])) raw)
    ,(rep ++ " formal identity", mutated (operandPath ++ [Key "name"]) (const (JStr "alias")) raw)
    ,(rep ++ " ordinal value", mutated (operandPath ++ [Key "ord"]) (const (JNum "1")) raw)
    ,(rep ++ " ordinal presence", mutated operandPath (\value -> case value of
        JObj fields -> JObj (filter ((/= "ord") . fst) fields); _ -> value) raw)
    ,(rep ++ " malformed namespace parent not normalized", mutated operandPath (\value -> case value of
        JObj fields -> JObj (fields ++ [("parent", JStr "")]); _ -> value) raw)
    ,(rep ++ " bankX", refused (route (method {msBankX = 1}) raw))
    ,(rep ++ " bankY", refused (route (method {msBankY = 0}) raw))
    ,(rep ++ " captures", mutated (rhsPath ++ [Key "free"]) (const (JArr [local "captured" "2"])) raw)
    ,(rep ++ " updatable", mutated (rhsPath ++ [Key "update"]) (const (JStr "updatable")) raw)
    ,(rep ++ " CAF context", mutated (rhsPath ++ [Key "ccs"]) (const (JStr "caf")) raw)
    ,(rep ++ " singleton context", mutated (rhsPath ++ [Key "ccs"]) (const (JStr "singleton")) raw)
    ,(rep ++ " unknown context decoder refusal", mutated (rhsPath ++ [Key "ccs"]) (const (JStr "unknown")) raw)
    ,(rep ++ " tick", mutated bodyPath (\expression -> JObj
        [("e",JStr "tick"),("tick",JStr "source"),("body",expression)]) raw)
    ,(rep ++ " no second formal", refused (route method (document rep name 2)))
    ,(rep ++ " unknown primitive", mutated (bodyPath ++ [Key "op",Key "name"]) (const (JStr "unknown#")) raw)
    ,(rep ++ " empty identity name decoder refusal", mutated (formalPath ++ [Key "name"]) (const (JStr "")) raw)
    ,(rep ++ " invalid public typed parent refused", case readAstDoc raw of
        Right ast -> let changed = ast {astItems = map poison (astItems ast)}
          in outside (Right (classifyWorkerDoc wanted method docHash sourceHash changed raw))
        Left _ -> False)]
  | (rep, name, other) <- [("float","negateFloat#","negateDouble#"), ("double","negateDouble#","negateFloat#")]
  , let raw = document rep name 1]
  where
    poison (AstBindGroup recursive binds) = AstBindGroup recursive
      [AstBind (binder {binderIdent = (binderIdent binder) {identParent = Just ""}}) rhs | AstBind binder rhs <- binds]
    poison other = other

-- Public constructors can be mispaired. This deliberately violates the
-- same-document prerequisite and ensures an admitted legacy plan cannot be
-- silently chosen in place of the separately admitted typed negation plan.
ambiguityChecks :: [(String, Bool)]
ambiguityChecks =
  [(rep ++ " conflicting typed/raw pair is ambiguous", case readAstDoc (document rep name 1) of
      Right ast -> case classifyWorkerDoc wanted method docHash sourceHash ast legacy of
        AmbiguousLanes -> unique (\_ -> True) (Right (classifyWorker wanted method docHash sourceHash legacy))
        _ -> False
      Left _ -> False)
  | (rep,name) <- [("float","negateFloat#"),("double","negateDouble#")]
  , let legacy = document "int" "-#" 2]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = directChecks ++ legacyChecks ++ refusalChecks ++ ambiguityChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("FP negate route: " ++ show (length checks) ++ " controls passed")
    else exitFailure
