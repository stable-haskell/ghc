-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-envelope and exact-plan checks. Synthetic JSTG is not
-- captured source, native differential evidence, or installed-JAR proof.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import FloatSubLiteral (projectFloatSubLiteralPlan)
import FpSubtract (projectFpSubtractPlan)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawSubByTwo" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

globalFor :: String -> JVal
globalFor name = JObj [("entity", JStr "binding"), ("unit", JStr "main")
  , ("module", JStr "Main"), ("name", JStr name), ("ns", JStr "v")]

global :: JVal
global = globalFor "rawSubByTwo"

formalId :: String -> String -> JVal
formalId name ordinal = JObj [("entity", JStr "binding"), ("name", JStr name)
  , ("ns", JStr "v"), ("ord", JNum ordinal)]

formalFor :: String -> JVal -> JVal
formalFor rep ident = JObj [("id", ident), ("reps", JArr [JStr rep])]

floatFormal :: JVal -> JVal
floatFormal = formalFor "float"

var :: JVal -> JVal
var ident = JObj [("var", ident)]

floatLiteral :: String -> JVal
floatLiteral bits = JObj [("lit", JObj [("l", JStr "float"), ("bits", JStr bits)])]

operation :: String -> [JVal] -> String -> JVal
operation name args resultRep = JObj [("e", JStr "op")
  , ("op", JObj [("k", JStr "primop"), ("name", JStr name)])
  , ("args", JArr args), ("result_reps", JArr [JStr resultRep])]

closure :: String -> String -> [JVal] -> String -> String -> JVal -> JVal
closure update ccs free formalRep resultRep body = JObj
  [("kind", JStr "closure"), ("update", JStr update), ("ccs", JStr ccs)
  , ("free", JArr free), ("args", JArr [formalFor formalRep (formalId "x" "0")])
  , ("type_reps", JArr [JStr resultRep]), ("body", body)]

documentWith :: JVal -> JVal -> JVal
documentWith topId workerRhs = JObj
  [("format", JStr "jstg"), ("version", JStr "2.2-draft")
  , ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")])
  , ("interface", JNull), ("opt", JStr "O1"), ("opt_flags", JArr [])
  , ("producer", JNull), ("profile", JNull), ("requires", JArr [])
  , ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr [])
  , ("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False)
      , ("binds", JArr [JObj [("binder", JObj [("id", topId)
          , ("reps", JArr [JStr "lifted"]), ("exported", JBool True)])
          , ("rhs", workerRhs)]])]])]

document :: [JVal] -> JVal
document args = documentWith global
  (closure "reentrant" "dont-care" [] "float" "float"
    (operation "minusFloat#" args "float"))

base :: JVal
base = document [var (formalId "x" "0"), floatLiteral "40000000"]

-- Sign-flip a decoded Int32 literal without host floating point: XOR bit 31.
flipSigned :: Integer -> Integer
flipSigned literal =
  let unsigned = if literal < 0 then literal + 4294967296 else literal
      flipped = if unsigned >= 2147483648 then unsigned - 2147483648 else unsigned + 2147483648
  in if flipped >= 2147483648 then flipped - 4294967296 else flipped

expectedCode :: Bool -> Integer -> Integer -> [Op]
expectedCode literalFirst literal flipped =
  [OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
  ++ (if literalFirst
      then [OLLoad 2, OLdcLong 2147483648, OLXor, OLStore 2
           , OLdcInt literal, OIntBitsToFloat, OLLoad 2, OL2I, OIntBitsToFloat]
      else [OLLoad 2, OL2I, OIntBitsToFloat, OLdcInt flipped, OIntBitsToFloat])
  ++ [OFAdd, OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 4
     ,OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]

project :: JVal -> Either String Plan
project = projectFloatSubLiteralPlan wanted method docHash sourceHash

accepted :: JVal -> Bool -> Integer -> Integer -> Bool
accepted doc literalFirst literal flipped = case project doc of
  Right plan -> validatePlan plan == Right () && pCode plan == expectedCode literalFirst literal flipped
    && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
    && pReserved plan == exactReserved
    && pMethod plan == MethodRef "hs/main/Main" "b7"
    && pDocHash plan == docHash && pSrcHash plan == sourceHash
    && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV110
    && (parseJson (encodePlan plan) >>= decodePlan) == Right plan
  Left _ -> False

refuses :: JVal -> Bool
refuses doc = isLeft (project doc)

legacyRefuses :: JVal -> Bool
legacyRefuses doc = case readAstDoc doc of
  Right ast -> isLeft (projectFpSubtractPlan wanted method docHash sourceHash ast)
  Left _ -> False

changeField :: String -> (JVal -> JVal) -> JVal -> JVal
changeField name change (JObj fields) = JObj
  [(key, if key == name then change value else value) | (key, value) <- fields]
changeField _ _ value = value

setField :: String -> JVal -> JVal -> JVal
setField name value (JObj fields) = JObj ((name, value) : filter ((/= name) . fst) fields)
setField _ _ value = value

markDeadEnd :: JVal -> JVal
markDeadEnd = changeField "bindings" markGroups
  where
    markGroups (JArr [JObj groupFields]) = JArr
      [changeField "binds" markBindings (JObj groupFields)]
    markGroups value = value
    markBindings (JArr [JObj bindingFields]) = JArr
      [changeField "rhs" (setField "dead_end" (JBool True)) (JObj bindingFields)]
    markBindings value = value

checks :: [(String, Bool)]
checks =
  [ ("formal minus raw 2.0 literal lowers exact v1.10 plan",
      accepted base False 1073741824 (flipSigned 1073741824))
  , ("raw 2.0 minus formal preserves source operand order",
      accepted (document [floatLiteral "40000000", var (formalId "x" "0")]) True 1073741824 (flipSigned 1073741824))
  , ("negative-zero literal flips to positive-zero constant without numeric conversion",
      accepted (document [var (formalId "x" "0"), floatLiteral "80000000"]) False (-2147483648) 0)
  , ("literal bit mutation changes only the constant", case (project base,
      project (document [var (formalId "x" "0"), floatLiteral "00000000"])) of
      (Right one, Right zero) -> pCode one == expectedCode False 1073741824 (flipSigned 1073741824)
        && pCode zero == expectedCode False 0 (flipSigned 0) && pCode one /= pCode zero
      _ -> False)
  , ("one formal conversion and one literal conversion join one OFAdd", case project base of
      Right plan -> length (filter (== OIntBitsToFloat) (pCode plan)) == 2
        && length (filter (== OL2I) (pCode plan)) == 1
        && length (filter (== OFAdd) (pCode plan)) == 1
      _ -> False)
  , ("literal-left worker flips the formal bits right", case
      project (document [floatLiteral "40000000", var (formalId "x" "0")]) of
      Right plan -> [OLLoad 2, OLdcLong 2147483648, OLXor, OLStore 2]
          `isInfixOf` pCode plan
        && OLdcInt 1073741824 `elem` pCode plan
      _ -> False)
  , ("formal-left worker carries no runtime flip and embeds flipped bits", case project base of
      Right plan -> OLXor `notElem` pCode plan
        && OLdcInt (flipSigned 1073741824) `elem` pCode plan
      _ -> False)
  , ("legacy two-formal FpSubtract still refuses the literal", legacyRefuses base)
  , ("legacy two-formal FpSubtract still refuses the literal-first worker",
      legacyRefuses (document [floatLiteral "40000000", var (formalId "x" "0")]))
  , ("wrong full worker identity refuses", refuses (documentWith (globalFor "other")
      (closure "reentrant" "dont-care" [] "float" "float"
        (operation "minusFloat#" [var (formalId "x" "0"), floatLiteral "40000000"] "float"))))
  , ("wrong formal ordinal refuses", refuses (document [var (formalId "x" "1"), floatLiteral "40000000"]))
  , ("formal representation mismatch refuses", refuses (documentWith global
      (JObj [("kind", JStr "closure"), ("update", JStr "reentrant"), ("ccs", JStr "dont-care")
        , ("free", JArr []), ("args", JArr [JObj [("id", formalId "x" "0"), ("reps", JArr [JStr "double"])]])
        , ("type_reps", JArr [JStr "float"]), ("body", operation "minusFloat#"
            [var (formalId "x" "0"), floatLiteral "40000000"] "float")])) )
  , ("extra formal refuses", refuses (documentWith global
      (JObj [("kind", JStr "closure"), ("update", JStr "reentrant"), ("ccs", JStr "dont-care")
        , ("free", JArr []), ("args", JArr [floatFormal (formalId "x" "0"), floatFormal (formalId "y" "1")])
        , ("type_reps", JArr [JStr "float"]), ("body", operation "minusFloat#"
            [var (formalId "x" "0"), floatLiteral "40000000"] "float")])) )
  , ("call body refuses", refuses (documentWith global
      (closure "reentrant" "dont-care" [] "float" "float"
        (JObj [("e", JStr "app"), ("fun", formalId "x" "0"), ("args", JArr [])]))))
  , ("case body refuses", refuses (documentWith global
      (closure "reentrant" "dont-care" [] "float" "float"
        (JObj [("e", JStr "case")
          , ("scrut", JObj [("e", JStr "lit"), ("lit", JObj [("l", JStr "float"), ("bits", JStr "40000000")])])
          , ("binder", floatFormal (formalId "caseResult" "1"))
          , ("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "float")])
          , ("alts", JArr [JObj [("con", JObj [("c", JStr "default")]), ("binders", JArr [])
              , ("rhs", operation "minusFloat#" [var (formalId "x" "0"), floatLiteral "40000000"] "float")]])]))))
  , ("dead-end closure refuses", refuses (markDeadEnd base))
  , ("two literals refuse", refuses (document [floatLiteral "40000000", floatLiteral "00000000"]))
  , ("two variables refuse", refuses (document [var (formalId "x" "0"), var (formalId "x" "0")]))
  , ("wrong arity with one operand refuses", refuses (document [var (formalId "x" "0")]))
  , ("wrong arity with three operands refuses", refuses (document
      [var (formalId "x" "0"), floatLiteral "40000000", floatLiteral "00000000"]))
  , ("wrong literal representation refuses", refuses (document
      [var (formalId "x" "0"), JObj [("lit", JObj [("l", JStr "double"), ("bits", JStr "3ff0000000000000")])]]))
  , ("malformed literal width refuses", refuses (document [var (formalId "x" "0"), floatLiteral "3f80000"]))
  , ("uppercase literal bits refuse", refuses (document [var (formalId "x" "0"), floatLiteral "3F800000"]))
  , ("extra literal field refuses", refuses (document [var (formalId "x" "0"), JObj [("lit", JObj
      [("l", JStr "float"), ("bits", JStr "40000000"), ("extra", JBool True)])]]))
  , ("wrong primop refuses", refuses (documentWith global
      (closure "reentrant" "dont-care" [] "float" "float"
        (operation "divideFloat#" [var (formalId "x" "0"), floatLiteral "40000000"] "float"))))
  , ("capture refuses", refuses (documentWith global
      (closure "reentrant" "dont-care" [formalId "captured" "1"] "float" "float"
        (operation "minusFloat#" [var (formalId "x" "0"), floatLiteral "40000000"] "float"))))
  , ("profiling CCS refuses", refuses (documentWith global
      (closure "reentrant" "caf" [] "float" "float"
        (operation "minusFloat#" [var (formalId "x" "0"), floatLiteral "40000000"] "float"))))
  , ("updatable closure refuses", refuses (documentWith global
      (closure "updatable" "dont-care" [] "float" "float"
        (operation "minusFloat#" [var (formalId "x" "0"), floatLiteral "40000000"] "float"))))
  , ("wrong bank assignment refuses", isLeft (projectFloatSubLiteralPlan wanted
      (method {msBankX = 1}) docHash sourceHash base))
  , ("wrong owner refuses", isLeft (projectFloatSubLiteralPlan wanted
      (method {msOwner = "hs/other/Main"}) docHash sourceHash base))
  , ("noncanonical method refuses", isLeft (projectFloatSubLiteralPlan wanted
      (method {msName = "b07"}) docHash sourceHash base))
  , ("bad document hash refuses", isLeft (projectFloatSubLiteralPlan wanted method "bad" sourceHash base))
  , ("duplicate selected worker refuses", isLeft (projectFloatSubLiteralPlan wanted method docHash sourceHash duplicate))
  ]
  where
    duplicate = case base of
      JObj fields -> let groups = case lookup "bindings" fields of
            Just (JArr values) -> values
            _ -> []
        in JObj [if key == "bindings" then (key, JArr (groups ++ groups)) else (key, value)
          | (key, value) <- fields]
      _ -> base

main :: IO ()
main = do
  let failed = [name | (name, False) <- checks]
  unless (null failed) $ do
    mapM_ (putStrLn . ("FAIL: " ++)) failed
    exitFailure
  putStrLn ("FloatSubLiteral checks passed: " ++ show (length checks))
