-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks of the actual pure comparison seam (source-UNRUN).
--
-- Part 1 checks the admission envelope with pinned synthetic documents
-- (same small-document idiom as the sibling projector checks): all
-- twelve pinned spellings admit under their lane, and envelope mutants
-- refuse. These synthetic documents omit the outer schema/header
-- prerequisite on purpose; they are not frontend exports or a native
-- semantic oracle. fixtures/plan-fp-compare/fp-compare/Main.hs supplies the later real
-- pinned-GHC/native/JAR differential. No generated program is executed
-- here.
--
-- Part 2 cross-checks the two independent semantics encodings in
-- FpCompare against each other over the full class grid: the ordering
-- rule 'decide' and the stranded-comparison-plus-cascade 'simulate'
-- must both equal every cell of the literal 'truthTable'. The literal
-- tables remain host-unverified until the real native/JAR differential
-- runs; a divergence there stays a failure, never a normalization.
--
-- Build with pinned GHC, -Wall -Werror -hide-all-packages -package base
-- and -i paths for plan, plan-model (PlanAdmission only),
-- jstg-reader, jstg-lowerer and worker-encoder. Run the resulting check
-- under the existing bounded sandbox. Makefile wiring is the
-- integrator's seam dependency (this directory is unwired pre-freeze).
module Main (main) where

import Data.List (isInfixOf)
import FpCompare
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wantedFloat, wantedDouble :: WantedWorker
wantedFloat = WantedWorker "main" "Main" "fltLt" "v"
wantedDouble = WantedWorker "main" "Main" "dblLt" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

first, second, globalFloat, globalDouble :: JVal
first = local "x" "0"
second = local "y" "0"
globalFloat = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "fltLt"), ("ns", JStr "v"), ("unit", JStr "main")]
globalDouble = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "dblLt"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

arg :: String -> JVal -> JVal
arg rep ident = JObj [("id", ident), ("reps", JArr [JStr rep])]

entry :: JVal -> String -> String -> [JVal] -> JVal
entry global rep operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg rep first, arg rep second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

document :: JVal -> String -> String -> [JVal] -> JVal
document global rep operation operands =
  JObj [("bindings", JArr [entry global rep operation operands])]

floatDoc :: String -> [JVal] -> JVal
floatDoc = document globalFloat "float"

doubleDoc :: String -> [JVal] -> JVal
doubleDoc = document globalDouble "double"

baseFloat, baseDouble :: JVal
baseFloat = floatDoc "ltFloat#" [var first, var second]
baseDouble = doubleDoc "<##" [var first, var second]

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

bindingPath, rhsPath, bodyPath, formalPath, operandPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalPath = rhsPath ++ [Key "args", Index 0]
operandPath = bodyPath ++ [Key "args", Index 0]

projectFloat :: JVal -> Either String FpCompareSpec
projectFloat = projectFpCompareSpec wantedFloat method docHash sourceHash

projectDouble :: JVal -> Either String FpCompareSpec
projectDouble = projectFpCompareSpec wantedDouble method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

containsRefusal :: String -> Either String a -> Bool
containsRefusal fragment (Left why) = fragment `isInfixOf` why
containsRefusal _ (Right _) = False

accepted :: (JVal -> Either String FpCompareSpec) -> JVal -> (FpCompareSpec -> Bool) -> Bool
accepted project doc predicate = case project doc of
  Left _ -> False
  Right spec -> predicate spec

expected :: FpLane -> FpRel -> FpCompareSpec -> Bool
expected lane rel spec = spec == FpCompareSpec lane rel (cmpOpFor lane rel) 2 4

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("admit float " ++ name, accepted projectFloat (floatDoc name [var first, var second])
      (expected FpFloat rel))
  | (name, rel) <- [("ltFloat#", FpLt), ("leFloat#", FpLe), ("eqFloat#", FpEq)
      ,("neFloat#", FpNe), ("geFloat#", FpGe), ("gtFloat#", FpGt)] ]
  ++ [ ("admit double " ++ name, accepted projectDouble (doubleDoc name [var first, var second])
      (expected FpDouble rel))
  | (name, rel) <- [("<##", FpLt), ("<=##", FpLe), ("==##", FpEq)
      ,("/=##", FpNe), (">=##", FpGe), (">##", FpGt)] ]
  ++ [ ("float operand order", accepted projectFloat (floatDoc "gtFloat#" [var second, var first])
          (\spec -> spec == FpCompareSpec FpFloat FpGt FCmpL 4 2))
     , ("double operand order", accepted projectDouble (doubleDoc ">##" [var second, var first])
          (\spec -> spec == FpCompareSpec FpDouble FpGt DCmpL 4 2))
     , ("float same formal twice", accepted projectFloat (floatDoc "eqFloat#" [var first, var first])
          (\spec -> spec == FpCompareSpec FpFloat FpEq FCmpG 2 2))
     , ("double same formal twice", accepted projectDouble (doubleDoc "==##" [var first, var first])
          (\spec -> spec == FpCompareSpec FpDouble FpEq DCmpG 2 2))
     , ("float polarity map", cmpOpFor FpFloat FpLt == FCmpG && cmpOpFor FpFloat FpLe == FCmpG
          && cmpOpFor FpFloat FpEq == FCmpG && cmpOpFor FpFloat FpNe == FCmpG
          && cmpOpFor FpFloat FpGe == FCmpL && cmpOpFor FpFloat FpGt == FCmpL)
     , ("double polarity map", cmpOpFor FpDouble FpLt == DCmpG && cmpOpFor FpDouble FpLe == DCmpG
          && cmpOpFor FpDouble FpEq == DCmpG && cmpOpFor FpDouble FpNe == DCmpG
          && cmpOpFor FpDouble FpGe == DCmpL && cmpOpFor FpDouble FpGt == DCmpL)
     , ("proposed wire names", map proposedWireOp [FCmpG, FCmpL, DCmpG, DCmpL]
          == ["fcmpg", "fcmpl", "dcmpg", "dcmpl"])
     -- The proposal gate literal is pinned: v1.5 is the accepted tail-call
     -- dialect, so a gate-string typo must fail the check, not pass it.
     , ("proposed gate", proposedGate == "native-plan-v1.6")
     -- Extra dont-care keys on envelope objects are ignored by the
     -- lookup-only readers (object dup-checks, field selects): admission
     -- holds. Only the operand shape is exact (fpOperand demands exactly
     -- one ordered formal var). This pins the leniency asymmetry
     -- explicitly; any future strictness change is a deliberate semantic
     -- change, not a silent tightening.
     , ("extra formal field admits", accepted projectFloat
          (alter formalPath (put "note" (JStr "dont-care")) baseFloat)
          (expected FpFloat FpLt))
     , ("extra rhs field admits", accepted projectFloat
          (alter rhsPath (put "note" (JStr "dont-care")) baseFloat)
          (expected FpFloat FpLt))
     , ("extra body field admits", accepted projectFloat
          (alter bodyPath (put "note" (JStr "dont-care")) baseFloat)
          (expected FpFloat FpLt))
     , ("extra binding field admits", accepted projectFloat
          (alter bindingPath (put "note" (JStr "dont-care")) baseFloat)
          (expected FpFloat FpLt))
     , ("extra op field admits", accepted projectFloat
          (alter (bodyPath ++ [Key "op"]) (put "note" (JStr "dont-care")) baseFloat)
          (expected FpFloat FpLt))
     -- The lane follows the formal reps, not the worker name: double
     -- formals under a float-named worker admit as a double worker.
     , ("lane follows reps not worker name", accepted projectFloat
          (alter (rhsPath ++ [Key "args", Index 0]) (put "reps" (JArr [JStr "double"]))
          (alter (rhsPath ++ [Key "args", Index 1]) (put "reps" (JArr [JStr "double"]))
          (floatDoc "<##" [var first, var second]))
          (expected FpDouble FpLt)
        && accepted projectDouble
          (alter (rhsPath ++ [Key "args", Index 0]) (put "reps" (JArr [JStr "float"]))
          (alter (rhsPath ++ [Key "args", Index 1]) (put "reps" (JArr [JStr "float"]))
          (doubleDoc "ltFloat#" [var first, var second]))
          (expected FpFloat FpLt))
     ]

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("no top-level binding", JObj [("bindings", JArr [])])
  , ("ambiguous top-level binding", JObj [("bindings", JArr
      [entry globalFloat "float" "ltFloat#" [var first, var second]
      ,entry globalFloat "float" "gtFloat#" [var first, var second]])])
  , ("duplicate document key", duplicate "bindings" (JArr []) baseFloat)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) baseFloat)
  , ("duplicate identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) baseFloat)
  , ("unknown identity field", alter (operandPath ++ [Key "var"]) (put "parent" (JStr "decoy")) baseFloat)
  , ("duplicate formal identities", alter (rhsPath ++ [Key "args", Index 1])
      (const (arg "float" first)) baseFloat)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) baseFloat)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") baseFloat)
  , ("operand ordinal missing", alter (operandPath ++ [Key "var"]) (dropKey "ord") baseFloat)
  , ("fully qualified operand decoy", alter (operandPath ++ [Key "var"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) baseFloat)
  , ("operand has var and lit", alter operandPath (put "lit" (JObj [])) baseFloat)
  , ("operand has extra field", alter operandPath (put "extra" (JBool True)) baseFloat)
  , ("empty operand", alter operandPath (const (JObj [])) baseFloat)
  -- Single-field non-var operand: the actual float-literal shape the
  -- projector header claims refuses (literals have no pinned spelling here).
  , ("literal operand", alter operandPath (const (JObj [("lit", JObj [])])) baseFloat)
  , ("missing operation", alter bodyPath (dropKey "op") baseFloat)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) baseFloat)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) baseFloat)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, var first])) baseFloat)
  , ("one formal", alter rhsPath (put "args" (JArr [arg "float" first])) baseFloat)
  , ("three formals", alter rhsPath
      (put "args" (JArr [arg "float" first, arg "float" second, arg "float" (local "z" "0")])) baseFloat)
  , ("capture", alter rhsPath (put "free" (JArr [first])) baseFloat)
  , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) baseFloat)
  , ("missing update", alter rhsPath (dropKey "update") baseFloat)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "float"])) baseFloat)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) baseFloat)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "float", JStr "float"])) baseFloat)
  , ("zero-width closure rep", alter rhsPath (put "type_reps" (JArr [])) baseFloat)
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "float", JStr "int"])) baseFloat)
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") baseFloat)
  ]
  ++ [("operand identity " ++ name, alter (operandPath ++ [Key "var"]) (put name value) baseFloat)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) baseFloat)
      | rep <- ["lifted", "word", "int", "int32", "int64", "double", "addr", "void"]]
  ++ [("mixed formal reps", alter (rhsPath ++ [Key "args", Index 1])
      (put "reps" (JArr [JStr "double"])) baseFloat)]
  ++ [("closure rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) baseFloat)
      | rep <- ["lifted", "word", "float", "double", "int64", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) baseFloat)
      | rep <- ["lifted", "word", "float", "double", "int64", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) baseFloat)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) baseFloat)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick"]]
  ++ [("float refuses " ++ operation,
        refused (projectFloat (floatDoc operation [var first, var second])))
      | operation <- ["plusFloat#", "+##", "<#", ">#", "==#", "<=#", ">=#", "/=#",
          "<##", "<=##", "compareFloat#", "cmpFloat#", "fcmp", "dcmp", "lcmp",
          "gtDouble#", "gtFloat", ""]]
  ++ [("double refuses " ++ operation,
        refused (projectDouble (doubleDoc operation [var first, var second])))
      | operation <- ["+##", "plusFloat#", ">#", "<#", "==#", "-##", "*##", "/##",
          "ltFloat#", "leFloat#", "compareDouble#", "cmpDouble#", "fcmp", "dcmp",
          "lcmp", ">", ""]]
  -- Binder-rep shapes outside exactly [float]: missing, multi, and non-list
  -- reps refuse via the repOf/array path (laneOfFormals admits only exact
  -- matching [float] or [double] pairs).
  ++ [("formal reps " ++ label, refused (projectFloat
        (alter formalPath (change (JArr [JStr "float"])) baseFloat)))
      | (label, change) <- [("missing", const (JObj [])),
          ("multi", const (JArr [JStr "float", JStr "float", JStr "float"])),
          ("non-list", const (JStr "float"))]]

  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) baseFloat)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  -- Ordinal as a non-number: the valueIdent catch-all refuses, but every
  -- existing ordinal mutant is JNum. Partial qualification likewise refuses
  -- (valueIdent demands absent-absent or full unit+module).
  ++ [("non-number ordinal", alter (formalPath ++ [Key "id"]) (put "ord" value) baseFloat)
      | value <- [JStr "0", JBool True, JObj []]]
  ++ [("partial formal identity", alter (formalPath ++ [Key "id"]) change baseFloat)
      | change <- [put "unit" (JStr "main"), put "module" (JStr "Main")]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [ ("bank mapping " ++ show (x, y), refused
      (projectFpCompareSpec wantedFloat (method {msBankX = x, msBankY = y}) docHash sourceHash baseFloat))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2147483648, 1)] ]
  ++ [("bad doc hash " ++ show hash, refused
        (projectFpCompareSpec wantedFloat method hash sourceHash baseFloat))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectFpCompareSpec wantedFloat method docHash "not-a-hash" baseFloat))
     ,("bad method name", refused (projectFpCompareSpec wantedFloat (method {msName = "bnotdigits"}) docHash sourceHash baseFloat))
     -- No-match worker selection refuses (selectTopWorker admits exactly
     -- one full-identity match; the existing negatives cover only
     -- empty/ambiguous binding lists, never a clean miss).
     ,("unknown worker name", refused (projectFpCompareSpec
          (wantedFloat {wwName = "noSuchWorker"}) method docHash sourceHash baseFloat))
     ,("unknown namespace", refused (projectFpCompareSpec (wantedFloat {wwNs = "c"}) method docHash sourceHash baseFloat))
     ,("empty wanted identity", refused (projectFpCompareSpec (wantedFloat {wwName = ""}) method docHash sourceHash baseFloat))
     ,("case diagnostic", containsRefusal "not a direct op" (projectFloat (alter bodyPath (put "e" (JStr "case")) baseFloat)))
     ]

-- Full class grid per relation: 9 classes x 9 classes. The literal
-- tables discriminate NaN against every class (row and column,
-- including NaN-vs-NaN), the unordered rule (only Ne fires), +0 vs -0
-- (equal under Eq/Le/Ge, ordered under none), infinities against every
-- finite class, and normals/denormals in both positions and orders.
truthChecks :: [(String, Bool)]
truthChecks = concatMap perRel [FpLt, FpLe, FpEq, FpNe, FpGe, FpGt]
  where
    perRel rel =
      [ ("table decide " ++ show rel, and
          [ decide rel left right == cell
          | (left, row) <- zip allClasses (truthTable rel)
          , (right, cell) <- zip allClasses row ])
      , ("table simulate " ++ show rel, and
          [ simulate rel left right == cell
          | (left, row) <- zip allClasses (truthTable rel)
          , (right, cell) <- zip allClasses row ])
      , ("table shape " ++ show rel, length (truthTable rel) == 9
          && all ((== 9) . length) (truthTable rel)
          && all (`elem` [0, 1]) (concat (truthTable rel)))
      ]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (projectFloat doc)) | (name, doc) <- negativeDocuments]
        ++ [(name ++ " (double lane)", refused (projectDouble
            (alter (rhsPath ++ [Key "args", Index 0]) (put "reps" (JArr [JStr "double"]))
            (alter (rhsPath ++ [Key "args", Index 1]) (put "reps" (JArr [JStr "double"]))
            (alter bindingPath (put "binder" binderDouble) doc)))))
          | (name, doc) <- laneIndependentNegatives]
        ++ truthChecks ++ parameterChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("FpCompareCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
  where
    binderDouble = JObj [("exported", JBool True), ("id", globalDouble)
      , ("reps", JArr [JStr "lifted"])]
    -- Envelope mutants that do not mention the lane also refuse under
    -- the double lane with double formals (base rebuilt per lane).
    laneIndependentNegatives =
      [ ("no top-level binding", JObj [("bindings", JArr [])])
      , ("duplicate document key", duplicate "bindings" (JArr []) baseDouble)
      , ("capture", alter rhsPath (put "free" (JArr [first])) baseDouble)
      , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) baseDouble)
      ]
