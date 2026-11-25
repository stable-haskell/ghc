-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-envelope and exact-plan checks. Synthetic JSTG is not
-- captured source, native differential evidence, or installed-JAR proof.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import DoubleSubLiteral (projectDoubleSubLiteralPlan)
import FpSubtract (projectFpSubtractPlan)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawSubByOneAndHalf" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

globalFor :: String -> JVal
globalFor name = JObj [("entity", JStr "binding"), ("unit", JStr "main")
  , ("module", JStr "Main"), ("name", JStr name), ("ns", JStr "v")]

local :: String -> String -> JVal
local name ordinal = JObj [("entity", JStr "binding"), ("name", JStr name)
  , ("ns", JStr "v"), ("ord", JNum ordinal)]

formal :: String -> JVal -> JVal
formal rep ident = JObj [("id", ident), ("reps", JArr [JStr rep])]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

doubleLiteral :: String -> JVal
doubleLiteral bits = JObj [("lit", JObj [("l", JStr "double"), ("bits", JStr bits)])]

operation :: String -> [JVal] -> String -> JVal
operation name args resultRep = JObj [("e", JStr "op")
  , ("op", JObj [("k", JStr "primop"), ("name", JStr name)])
  , ("args", JArr args), ("result_reps", JArr [JStr resultRep])]

closure :: String -> String -> [JVal] -> [JVal] -> String -> JVal -> JVal
closure update ccs free args resultRep body = JObj
  [("kind", JStr "closure"), ("update", JStr update), ("ccs", JStr ccs)
  , ("free", JArr free), ("args", JArr args), ("type_reps", JArr [JStr resultRep])
  , ("body", body)]

documentWith :: String -> JVal -> JVal
documentWith topName rhs = JObj
  [("format", JStr "jstg"), ("version", JStr "2.2-draft")
  , ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")])
  , ("interface", JNull), ("opt", JStr "O1"), ("opt_flags", JArr [])
  , ("producer", JNull), ("profile", JNull), ("requires", JArr [])
  , ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr [])
  , ("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False)
      , ("binds", JArr [JObj [("binder", JObj [("id", globalFor topName)
          , ("reps", JArr [JStr "lifted"]), ("exported", JBool True)])
          , ("rhs", rhs)]])]])]

document :: [JVal] -> JVal
document args = documentWith "rawSubByOneAndHalf"
  (closure "reentrant" "dont-care" [] [formal "double" (local "x" "0")] "double"
    (operation "-##" args "double"))

base :: JVal
base = document [var (local "x" "0"), doubleLiteral "3ff8000000000000"]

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

remove :: String -> JVal -> JVal
remove name (JObj fields) = JObj (filter ((/= name) . fst) fields)
remove _ value = value

rhsPath, bodyPath :: [Step]
rhsPath = [Key "bindings", Index 0, Key "binds", Index 0, Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]

project :: JVal -> Either String Plan
project = projectDoubleSubLiteralPlan wanted method docHash sourceHash

oldTwoFormalRefuses :: JVal -> Bool
oldTwoFormalRefuses doc = case readAstDoc doc of
  Right ast -> isLeft (projectFpSubtractPlan wanted method docHash sourceHash ast)
  Left _ -> False

accepted :: JVal -> Bool -> Integer -> Bool
accepted doc literalFirst literal = case project doc of
  Right plan -> validatePlan plan == Right () && pCode plan == expectedCode literalFirst literal
    && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    && pReserved plan == exactReserved
    && pWorker plan == WorkerIdent "main" "Main" "rawSubByOneAndHalf" "v"
    && pMethod plan == MethodRef "hs/main/Main" "b7"
    && pDocHash plan == docHash && pSrcHash plan == sourceHash
    && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV110
    && (parseJson (encodePlan plan) >>= decodePlan) == Right plan
  Left _ -> False

expectedCode :: Bool -> Integer -> [Op]
expectedCode literalFirst literal =
  [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
  ++ (if literalFirst then [OLLoad 2, OLStore 4] else [OLdcLong literal, OLStore 4])
  ++ [OLLoad 4, OLdcLong (-9223372036854775808), OLXor, OLStore 4]
  ++ (if literalFirst then [OLdcLong literal, OLongBitsToDouble, OLLoad 4, OLongBitsToDouble]
      else [OLLoad 2, OLongBitsToDouble, OLLoad 4, OLongBitsToDouble])
  ++ [ODAdd, ODoubleToRawLongBits, OLStore 6, OALoad 1, OGetField, OLdcInt 0
     , OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

refuses :: JVal -> Bool
refuses doc = isLeft (project doc)

checks :: [(String, Bool)]
checks =
  [ ("formal subtract literal lowers exact v1.10 plan", accepted base False 4609434218613702656)
  , ("current nonprofiling CCS is admitted", accepted
      (alter rhsPath (put "ccs" (JStr "current")) base) False 4609434218613702656)
  , ("missing CCS refuses", refuses (alter rhsPath (remove "ccs") base))
  , ("named/profiling CCS refuses", refuses (alter rhsPath
      (put "ccs" (JStr "named:profile")) base))
  , ("literal subtract formal preserves source operand order",
      accepted (document [doubleLiteral "3ff0000000000000", var (local "x" "0")]) True 4607182418800017408)
  , ("negative-zero bits become signed ldc_long exactly",
      accepted (document [var (local "x" "0"), doubleLiteral "8000000000000000"]) False (-9223372036854775808))
  , ("high NaN payload bits become exact signed ldc_long",
      accepted (document [var (local "x" "0"), doubleLiteral "fff8123456789abc"])
        False (-2231783815341380))
  , ("literal bit mutation changes only the constant", case (project base,
      project (document [var (local "x" "0"), doubleLiteral "0000000000000000"])) of
      (Right one, Right zero) -> pCode one == expectedCode False 4609434218613702656
        && pCode zero == expectedCode False 0 && pCode one /= pCode zero
      _ -> False)
  , ("two raw-bit conversions, one sign flip and one dadd are explicit", case project base of
      Right plan -> length (filter (== OLongBitsToDouble) (pCode plan)) == 2
        && length (filter (== ODoubleToRawLongBits) (pCode plan)) == 1
        && length (filter (== ODAdd) (pCode plan)) == 1
        && length (filter (== OLXor) (pCode plan)) == 1
        && length (filter (== OLdcLong (-9223372036854775808)) (pCode plan)) == 1
        && ODDiv `notElem` pCode plan
        && OI2L `notElem` pCode plan && OLAnd `notElem` pCode plan
      _ -> False)
  , ("literal-left flips the formal slot, formal-left flips the literal slot",
      case (project (document [doubleLiteral "3ff8000000000000", var (local "x" "0")]), project base) of
      (Right litLeft, Right formLeft) ->
        pCode litLeft == expectedCode True 4609434218613702656
        && pCode formLeft == expectedCode False 4609434218613702656
        && pCode litLeft /= pCode formLeft
      _ -> False)
  , ("old v1.4 two-formal projector still refuses unary literal", oldTwoFormalRefuses base)
  , ("wrong full worker identity refuses", refuses (documentWith "other"
      (closure "reentrant" "dont-care" [] [formal "double" (local "x" "0")] "double"
        (operation "-##" [var (local "x" "0"), doubleLiteral "3ff0000000000000"] "double"))))
  , ("wrong formal ordinal refuses", refuses (document [var (local "x" "1"), doubleLiteral "3ff0000000000000"]))
  , ("wrong formal representation refuses", refuses (documentWith "rawSubByOneAndHalf"
      (closure "reentrant" "dont-care" [] [formal "float" (local "x" "0")] "double"
        (operation "-##" [var (local "x" "0"), doubleLiteral "3ff0000000000000"] "double"))))
  , ("extra formal refuses", refuses (documentWith "rawSubByOneAndHalf"
      (closure "reentrant" "dont-care" [] [formal "double" (local "x" "0"), formal "double" (local "y" "1")] "double"
        (operation "-##" [var (local "x" "0"), doubleLiteral "3ff0000000000000"] "double"))))
  , ("call body refuses", refuses (alter bodyPath (const (JObj
      [("e", JStr "app"), ("fun", local "x" "0"), ("args", JArr [])])) base))
  , ("case body refuses", refuses (alter bodyPath (const (JObj
      [("e", JStr "case"), ("scrut", JObj [("e", JStr "lit"), ("lit", doubleLiteral "3ff0000000000000")])
      , ("binder", formal "double" (local "caseResult" "1"))
      , ("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "double")])
      , ("alts", JArr [JObj [("con", JObj [("c", JStr "default")]), ("binders", JArr [])
          , ("rhs", operation "-##" [var (local "x" "0"), doubleLiteral "3ff0000000000000"] "double")]])])) base))
  , ("dead-end closure refuses", refuses (alter rhsPath
      (put "dead_end" (JBool True)) base))
  , ("one operand refuses", refuses (document [var (local "x" "0")]))
  , ("three operands refuse", refuses (document
      [var (local "x" "0"), doubleLiteral "3ff0000000000000", doubleLiteral "0"]))
  , ("two literals refuse", refuses (document [doubleLiteral "3ff0000000000000", doubleLiteral "0"]))
  , ("two variables refuse", refuses (document [var (local "x" "0"), var (local "x" "0")]))
  , ("FloatBits literal refuses", refuses (document [var (local "x" "0")
      , JObj [("lit", JObj [("l", JStr "float"), ("bits", JStr "3f800000")])]]))
  , ("fifteen-digit DoubleBits literal refuses", refuses
      (document [var (local "x" "0"), doubleLiteral "3ff000000000000"]))
  , ("uppercase DoubleBits literal refuses", refuses
      (document [var (local "x" "0"), doubleLiteral "3FF0000000000000"]))
  , ("extra DoubleBits field refuses", refuses (document [var (local "x" "0")
      , JObj [("lit", JObj [("l", JStr "double"), ("bits", JStr "3ff0000000000000")
          , ("extra", JBool True)])]]))
  , ("minusDouble# phantom name refuses", refuses (documentWith "rawSubByOneAndHalf"
      (closure "reentrant" "dont-care" [] [formal "double" (local "x" "0")] "double"
        (operation "minusDouble#" [var (local "x" "0"), doubleLiteral "3ff0000000000000"] "double"))))
  , ("wrong primop refuses", refuses (documentWith "rawSubByOneAndHalf"
      (closure "reentrant" "dont-care" [] [formal "double" (local "x" "0")] "double"
        (operation "/##" [var (local "x" "0"), doubleLiteral "3ff0000000000000"] "double"))))
  , ("capture refuses", refuses (alter rhsPath
      (put "free" (JArr [local "captured" "2"])) base))
  , ("profiling CCS refuses", refuses (alter rhsPath
      (put "ccs" (JStr "caf")) base))
  , ("updatable closure refuses", refuses (alter rhsPath
      (put "update" (JStr "updatable")) base))
  , ("wrong bank refuses", isLeft (projectDoubleSubLiteralPlan wanted
      (method {msBankX = 1}) docHash sourceHash base))
  , ("wrong owner refuses", isLeft (projectDoubleSubLiteralPlan wanted
      (method {msOwner = "hs/other/Main"}) docHash sourceHash base))
  , ("noncanonical method refuses", isLeft (projectDoubleSubLiteralPlan wanted
      (method {msName = "b07"}) docHash sourceHash base))
  , ("bad doc hash refuses", isLeft (projectDoubleSubLiteralPlan wanted method
      "bad" sourceHash base))
  , ("duplicate selected worker refuses", isLeft (projectDoubleSubLiteralPlan wanted method
      docHash sourceHash duplicate))
  ]
  where
    duplicate = case base of
      JObj fields -> let groups = case lookup "bindings" fields of
            Just (JArr values) -> values
            _ -> []
        in JObj [(key, if key == "bindings" then JArr (groups ++ groups) else value)
          | (key, value) <- fields]
      _ -> base

main :: IO ()
main = do
  let failed = [name | (name, False) <- checks]
  unless (null failed) $ do
    mapM_ (putStrLn . ("FAIL: " ++)) failed
    exitFailure
  putStrLn ("DoubleSubLiteral checks passed: " ++ show (length checks))
