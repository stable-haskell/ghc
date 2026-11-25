-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Focused MethodSpec bank/owner boundary checks for the new unary lane.
module Main (main) where

import Control.Monad (unless)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import PlanRoute (routeWorker)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawChr" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

local :: String -> JVal
local name = JObj [("entity", JStr "binding"), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum "0")]

docFor :: String -> JVal
docFor operation = JObj [("bindings", JArr [JObj
  [("binder", JObj [("exported", JBool True),
     ("id", JObj [("entity", JStr "binding"), ("module", JStr "Main"),
       ("name", JStr "rawChr"), ("ns", JStr "v"), ("unit", JStr "main")]),
     ("reps", JArr [JStr "lifted"])]),
   ("rhs", JObj [("args", JArr [JObj [("id", local "x"), ("reps", JArr [JStr "int"])] ]),
     ("body", JObj [("args", JArr [JObj [("var", local "x")]]), ("e", JStr "op"),
       ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
       ("result_reps", JArr [JStr "word"])]),
     ("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
     ("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  ])]

accepted :: Either String Plan -> Bool
accepted (Right plan) = validatePlan plan == Right ()
  && pWorker plan == WorkerIdent "main" "Main" "rawChr" "v"
  && pMethod plan == MethodRef "hs/main/Main" "b7"
accepted (Left _) = False

refused :: Either String Plan -> Bool
refused (Left message) = not (null message)
refused (Right _) = False

main :: IO ()
main = do
  let project spec = routeWorker wanted spec (replicate 64 'a') (replicate 64 'b') (docFor "chr#")
      checks =
        [ ("canonical worker binding", accepted (project method))
        , ("unsupported primitive refuses through dispatcher", refused
            (routeWorker wanted method (replicate 64 'a') (replicate 64 'b') (docFor "ord#")))
        , ("X0 is mandatory", refused (project (method { msBankX = 1 })))
        , ("Y1 is mandatory", refused (project (method { msBankY = 0 })))
        , ("exact generated owner is mandatory", refused (project (method { msOwner = "hs/main/Other" })))
        , ("canonical b<label> is mandatory", refused (project (method { msName = "b00" })))
        ]
      failures = [name | (name, passed) <- checks, not passed]
  unless (null failures) $ do
    mapM_ (hPutStrLn stderr . ("CharChrRouteCheck: " ++)) failures
    exitFailure
  putStrLn ("ALL " ++ show (length checks) ++ " CHAR CHR ROUTE CHECKS PASSED")
