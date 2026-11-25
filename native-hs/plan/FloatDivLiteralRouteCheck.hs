-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | PlanRoute integration controls. These expect Muse's frozen shared route
-- registration; they are intentionally UNRUN until that wiring lands.
module Main (main) where

import Data.Either (isLeft)
import FloatDiv (projectFloatDivPlan)
import FloatDivLiteral (projectFloatDivLiteralPlan)
import FloatSubLiteral (projectFloatSubLiteralPlan)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (LaneVerdict (..), classifyWorker, classifyWorkerDoc)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

hashA, hashB :: String
hashA = replicate 64 'a'
hashB = replicate 64 'b'

worker :: String -> WantedWorker
worker name = WantedWorker "main" "Main" name "v"

method :: String -> MethodSpec
method label = MethodSpec "hs/main/Main" label 0 1

global :: String -> JVal
global name = JObj [("entity", JStr "binding"), ("unit", JStr "main")
  , ("module", JStr "Main"), ("name", JStr name), ("ns", JStr "v")]

local :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "x")
  , ("ns", JStr "v"), ("ord", JNum "0")]

formal :: JVal
formal = JObj [("id", local), ("reps", JArr [JStr "float"])]

var :: JVal
var = JObj [("var", local)]

literal :: String -> JVal
literal bits = JObj [("lit", JObj [("l", JStr "float"), ("bits", JStr bits)])]

rawDocument :: String -> String -> JVal
rawDocument name bits = JObj
  [("format", JStr "jstg"), ("version", JStr "2.2-draft")
  , ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")])
  , ("interface", JNull), ("opt", JStr "O1"), ("opt_flags", JArr [])
  , ("producer", JNull), ("profile", JNull), ("requires", JArr [])
  , ("constructors", JArr []), ("tycons", JArr []), ("externals", JArr [])
  , ("bindings", JArr [JObj [("kind", JStr "bind"), ("rec", JBool False)
      , ("binds", JArr [JObj [("binder", JObj [("id", global name)
          , ("reps", JArr [JStr "lifted"]), ("exported", JBool True)])
          , ("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant")
              , ("ccs", JStr "dont-care"), ("free", JArr [])
              , ("args", JArr [formal]), ("type_reps", JArr [JStr "float"])
              , ("body", JObj [("e", JStr "op")
                  , ("op", JObj [("k", JStr "primop"), ("name", JStr "divideFloat#")])
                  , ("args", JArr (if name == "rawTwoDiv" then [literal bits, var] else [var, literal bits])), ("result_reps", JArr [JStr "float"])])])]])]])]

route :: String -> String -> JVal -> Either String LaneVerdict
route name label raw = do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc (worker name) (method label) hashA hashB ast raw)

unique :: String -> String -> String -> Bool
unique name label bits =
  let raw = rawDocument name bits
  in case (readAstDoc raw, route name label raw) of
    (Right _, Right (UniqueAdmitted plan)) -> validatePlan plan == Right ()
      && projectFloatDivLiteralPlan (worker name) (method label) hashA hashB raw == Right plan
      && pAdmission plan == Admission (pWorker plan) hashA hashB planGateV110
      && pCode plan == expectedCode bits (name == "rawTwoDiv")
    _ -> False

expectedCode :: String -> Bool -> [Op]
expectedCode bits literalFirst =
  let constant = case bits of
        "40000000" -> 1073741824
        "80000000" -> -2147483648
        "00000000" -> 0
        _ -> -1
  in [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
     ++ (if literalFirst
           then [OLdcInt constant, OIntBitsToFloat, OLLoad 2, OL2I, OIntBitsToFloat]
           else [OLLoad 2, OL2I, OIntBitsToFloat, OLdcInt constant, OIntBitsToFloat])
     ++ [OFDiv, OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 4
        ,OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]


outside :: String -> String -> JVal -> Bool
outside name label raw = case route name label raw of
  Right OutsideNativeIR -> True
  _ -> False

checks :: [(String, Bool)]
checks =
  [ ("formal divided by 2.0 worker enters typed route with exact bits", unique "rawDivByTwo" "b7" "40000000")
  , ("2.0 divided by formal worker enters typed route with exact bits", unique "rawTwoDiv" "b8" "40000000")
  , ("negative-zero divisor operand preserves order", unique "rawDivByTwo" "b9" "80000000")
  , ("legacy raw classifier does not claim the new literal family",
      case classifyWorker (worker "rawDivByTwo") (method "b7") hashA hashB
          (rawDocument "rawDivByTwo" "40000000") of
        OutsideNativeIR -> True
        _ -> False)
  , ("original v1.8 binary projector still refuses a literal", isLeft
      (projectFloatDivPlan (worker "rawDivByTwo") (method "b7") hashA hashB
        (rawDocument "rawDivByTwo" "40000000")))
  , ("minusFloat# mutant refuses Div projector and enters Sub lane exactly",
      let mutated = case rawDocument "rawDivByTwo" "40000000" of
            JObj fields -> JObj [(key, if key == "bindings" then alterOperation value else value)
              | (key, value) <- fields]
            _ -> JNull
      in isLeft (projectFloatDivLiteralPlan (worker "rawDivByTwo") (method "b7") hashA hashB mutated)
        && case route "rawDivByTwo" "b7" mutated of
          Right (UniqueAdmitted plan) ->
            projectFloatSubLiteralPlan (worker "rawDivByTwo") (method "b7") hashA hashB mutated == Right plan
          _ -> False)
  , ("truly unknown primop remains outside route", outside "rawDivByTwo" "b7"
      (case rawDocument "rawDivByTwo" "40000000" of
        JObj fields -> JObj [(key, if key == "bindings" then alterOperationUnknown value else value)
          | (key, value) <- fields]
        _ -> JNull))
  , ("literal bit mutation changes the routed plan", case route "rawDivByTwo" "b7"
      (rawDocument "rawDivByTwo" "40000000") of
        Right (UniqueAdmitted one) -> case route "rawDivByTwo" "b7"
            (rawDocument "rawDivByTwo" "00000000") of
          Right (UniqueAdmitted zero) -> pCode one /= pCode zero
            && pCode zero == expectedCode "00000000" False -- only the projector controls its exact route
          _ -> False
        _ -> False)
  ]
  where
    alterOperation = alterOperationWith "minusFloat#"
    alterOperationUnknown = alterOperationWith "remFloat#"
    alterOperationWith opName (JArr [JObj groupFields]) = JArr [JObj
      [(key, if key == "binds" then alterBindsWith opName value else value) | (key, value) <- groupFields]]
    alterOperationWith _ value = value
    alterBindsWith opName (JArr [JObj bindFields]) = JArr [JObj
      [(key, if key == "rhs" then alterRhsWith opName value else value) | (key, value) <- bindFields]]
    alterBindsWith _ value = value
    alterRhsWith opName (JObj rhsFields) = JObj
      [(key, if key == "body" then alterBodyWith opName value else value) | (key, value) <- rhsFields]
    alterRhsWith _ value = value
    alterBodyWith opName (JObj bodyFields) = JObj
      [(key, if key == "op" then JObj [("k", JStr "primop"), ("name", JStr opName)] else value)
        | (key, value) <- bodyFields]
    alterBodyWith _ value = value

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("FloatDivLiteral route: " ++ show (length checks) ++ " controls passed")
    else exitFailure
