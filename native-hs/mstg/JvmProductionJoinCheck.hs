-- SPDX-License-Identifier: Apache-2.0
-- Exercise nullary join points through production block planning and assembly.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import JvmProductionLower (lowerProductionArchive)
import MstgAst

local :: String -> Integer -> MstgIdent
local name n = MstgIdent Nothing Nothing "v" name Nothing (Just n)

example :: String -> [String] -> [String] -> MstgExpr -> MstgExpr -> Either String ()
example update decl result rhs body = () <$ lowerProductionArchive [m]
  where
    top = MstgIdent (Just "main") (Just "Join") "v" "entry" Nothing Nothing
    b v reps = MstgBinder v (map MstgRep reps) Nothing
    closure mode args expr reps =
      MClosure mode "dont-care" [] args expr (Just (map MstgRep reps)) Nothing
    j = MstgBind (b joinId ["lifted"]) (closure update [] rhs decl)
    f = MstgBind (b top ["lifted"])
      (closure "reentrant" [b x ["int"], b token ["void"]]
        (MLetNoEscape False [j] body) result)
    m = MstgModule
      { mstgUnit = "main", mstgName = "Join", mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False [f]] }

x, token, joinId :: MstgIdent
x = local "x" 0
token = local "s" 1
joinId = local "j" 2

main :: IO ()
main = do
  let pair = ["int", "int"]
      op = MOp (MPrimOp "quotRemInt#")
             [MVarArg x, MLitArg (NumberLit "int" "3")] (map MstgRep pair) Nothing
      jump = example "jumped-to" pair pair op
      ok = either fail pure
      rejects needle res = unless (either (isInfixOf needle) (const False) res)
        (fail ("expected " ++ needle ++ ", got " ++ show res))
  ok (jump (MVar joinId))
  ok (jump (MApp joinId []))
  ok (example "jumped-to" [] [] (MOp (MPrimOp "yield#") [MVarArg token] [] Nothing)
        (MVar joinId))
  rejects "join result shape" (example "jumped-to" pair ["int"] op (MVar joinId))
  rejects "nullary join" (jump (MApp joinId [MVarArg x]))
  rejects "multi-result local thunk" (example "updatable" pair pair op (MVar joinId))
  rejects "multi-result local thunk" (example "single-entry" pair pair op (MVar joinId))
