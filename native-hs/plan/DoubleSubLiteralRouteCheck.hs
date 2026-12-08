-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | PlanRoute integration controls; UNRUN until Muse registers the lane.
module Main (main) where

import Data.Either (isLeft)
import DoubleDivLiteral (projectDoubleDivLiteralPlan)
import DoubleSubLiteral (projectDoubleSubLiteralPlan)
import FpSubtract (projectFpSubtractPlan)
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
formal = JObj [("id", local), ("reps", JArr [JStr "double"])]

var :: JVal
var = JObj [("var", local)]

literal :: String -> JVal
literal bits = JObj [("lit", JObj [("l", JStr "double"), ("bits", JStr bits)])]

rawDocument :: String -> String -> Bool -> JVal
rawDocument name bits literalFirst = JObj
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
              , ("args", JArr [formal]), ("type_reps", JArr [JStr "double"])
              , ("body", JObj [("e", JStr "op")
                  , ("op", JObj [("k", JStr "primop"), ("name", JStr "-##")])
                  , ("args", JArr (if literalFirst then [literal bits, var] else [var, literal bits]))
                  , ("result_reps", JArr [JStr "double"])])])]])]])]

route :: String -> String -> JVal -> Either String LaneVerdict
route name label raw = do
  ast <- readAstDoc raw
  Right (classifyWorkerDoc (worker name) (method label) hashA hashB ast raw)

unique :: String -> String -> String -> Bool -> Integer -> Bool
unique name label bits literalFirst expected =
  let raw = rawDocument name bits literalFirst
  in case (readAstDoc raw, route name label raw) of
    (Right _, Right (UniqueAdmitted plan)) -> validatePlan plan == Right ()
      && projectDoubleSubLiteralPlan (worker name) (method label) hashA hashB raw == Right plan
      && pAdmission plan == Admission (pWorker plan) hashA hashB planGateV110
      && pCode plan == expectedCode literalFirst expected
    _ -> False

expectedCode :: Bool -> Integer -> [Op]
expectedCode literalFirst litBits =
  [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
  ++ (if literalFirst then [OLLoad 2, OLStore 4] else [OLdcLong litBits, OLStore 4])
  ++ [OLLoad 4, OLdcLong (-9223372036854775808), OLXor, OLStore 4]
  ++ (if literalFirst then [OLdcLong litBits, OLongBitsToDouble, OLLoad 4, OLongBitsToDouble]
      else [OLLoad 2, OLongBitsToDouble, OLLoad 4, OLongBitsToDouble])
  ++ [ODAdd, ODoubleToRawLongBits, OLStore 6, OALoad 1, OGetField, OLdcInt 0
     , OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

oldTwoFormalRefuses :: String -> String -> String -> Bool -> Bool
oldTwoFormalRefuses name label bits literalFirst =
  case readAstDoc (rawDocument name bits literalFirst) of
    Right ast -> isLeft (projectFpSubtractPlan (worker name) (method label) hashA hashB ast)
    Left _ -> False

outside :: String -> String -> JVal -> Bool
outside name label raw = case route name label raw of
  Right OutsideNativeIR -> True
  _ -> False

refused :: String -> String -> JVal -> Bool
refused name label raw = case route name label raw of
  Left _ -> True
  Right OutsideNativeIR -> True
  _ -> False

checks :: [(String, Bool)]
checks =
  [("literal-right worker routes with exact 1.5 bits",
      unique "rawSubByOneAndHalf" "b7" "3ff8000000000000" False 4609434218613702656)
  ,("literal-left worker routes and preserves source operand order",
      unique "rawOneAndHalfSubX" "b8" "3ff8000000000000" True 4609434218613702656)
  ,("negative-zero literal routes as signed ldc_long",
      unique "rawSubZero" "b9" "8000000000000000" False (-9223372036854775808))
  ,("legacy raw classifier does not claim the literal lane",
      case classifyWorker (worker "rawSubByOneAndHalf") (method "b7") hashA hashB
          (rawDocument "rawSubByOneAndHalf" "3ff8000000000000" False) of
        OutsideNativeIR -> True; _ -> False)
  ,("old v1.4 projector continues to refuse unary literal",
      oldTwoFormalRefuses "rawSubByOneAndHalf" "b7" "3ff0000000000000" False)
  ,("phantom minusDouble# remains outside route",
      outside "rawSubByOneAndHalf" "b7" (mutateOp "minusDouble#" (rawDocument "rawSubByOneAndHalf" "3ff8000000000000" False)))
  ,("different arithmetic operation is refused by sub and routes to div literal lane",
      let mutated = mutateOp "/##" (rawDocument "rawSubByOneAndHalf" "3ff8000000000000" False)
        in isLeft (projectDoubleSubLiteralPlan (worker "rawSubByOneAndHalf") (method "b7") hashA hashB mutated)
          && case (route "rawSubByOneAndHalf" "b7" mutated
              , projectDoubleDivLiteralPlan (worker "rawSubByOneAndHalf") (method "b7") hashA hashB mutated) of
            (Right (UniqueAdmitted routed), Right divPlan) -> routed == divPlan
            _ -> False)
  ,("malformed 15-digit bits refuse before route classification",
      refused "rawSubByOneAndHalf" "b7" (rawDocument "rawSubByOneAndHalf" "3ff800000000000" False))
  ,("literal bit mutation changes routed plan", case route "rawSubByOneAndHalf" "b7"
      (rawDocument "rawSubByOneAndHalf" "3ff8000000000000" False) of
        Right (UniqueAdmitted one) -> case route "rawSubByOneAndHalf" "b7"
            (rawDocument "rawSubByOneAndHalf" "0000000000000000" False) of
          Right (UniqueAdmitted zero) -> pCode one /= pCode zero
            && pCode zero == expectedCode False 0
          _ -> False
        _ -> False)
  ,("positive-zero literal routes with exact signed ldc_long",
      unique "rawSubPosZero" "b10" "0000000000000000" False 0)
  ,("least-magnitude negative-subnormal literal (8000000000000001) routes with exact signed ldc_long",
      unique "rawSubNegTiny" "b11" "8000000000000001" False (-9223372036854775807))]
  where
    mutateOp name (JObj fields) = JObj [(key, if key == "bindings" then alterBindings value else value)
      | (key, value) <- fields]
      where
        alterBindings (JArr [JObj group]) = JArr [JObj
          [(key, if key == "binds" then alterBind value else value) | (key, value) <- group]]
        alterBindings value = value
        alterBind (JArr [JObj bind]) = JArr [JObj
          [(key, if key == "rhs" then alterRhs value else value) | (key, value) <- bind]]
        alterBind value = value
        alterRhs (JObj rhs) = JObj [(key, if key == "body" then alterBody value else value)
          | (key, value) <- rhs]
        alterRhs value = value
        alterBody (JObj body) = JObj [(key, if key == "op" then JObj
          [("k", JStr "primop"), ("name", JStr name)] else value) | (key, value) <- body]
        alterBody value = value
    mutateOp _ value = value

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("DoubleSubLiteral route: " ++ show (length checks) ++ " controls passed")
    else exitFailure
