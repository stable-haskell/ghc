-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for join-capture expansion (slot lexjoin, Goal
-- 0037): a recursive worker referring to an outer zero-arg
-- @jumped-to@ join. Through the public emitter only
-- ('lowerProductionArchive'); no internals.
--
-- * Regression: @checkAllZeroes@\/@$j@\/@$j1@ (BigNat) and @go@\/@$j2@
--   (Backend.Native) shapes -- a recursive let worker tail-jumping
--   an outer nullary multi-result\/void join -- refused with
--   @variable lane mismatch $j@\/@$j2@ before expansion.
-- * Positive: the same shapes emit (true tail jump: the join body
--   expands in the worker frame over transitively captured lanes).
-- * Negative: join used as an argument (escape), a self-referential
--   join, and a join body capturing a younger out-of-scope binding
--   all refuse fail-closed.
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import JvmProductionLower (lowerProductionArchive)
import MstgAst
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

top :: String -> MstgIdent
top n = MstgIdent (Just "main") (Just "LexjoinCheck") "v" n Nothing Nothing
lid :: String -> Integer -> MstgIdent
lid n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
lb :: String -> [String] -> Integer -> MstgBinder
lb n rs o = MstgBinder (lid n o) (map MstgRep rs) Nothing
lit :: String -> MstgArg
lit v = MLitArg (NumberLit "int" v)
pair :: [String]
pair = ["word", "word"]
closure :: String -> [MstgIdent] -> [MstgBinder] -> MstgExpr -> [String] -> MstgRhs
closure upd free args body reps =
  MClosure upd "dont-care" free args body (Just (map MstgRep reps)) Nothing
qr :: MstgExpr
qr = MOp (MPrimOp "quotRemInt#") [MVarArg (lid "msw" 10), lit "10"]
       (map MstgRep ["int", "int"]) Nothing
intCase :: MstgExpr -> MstgExpr -> MstgExpr -> MstgExpr
intCase scrut onOne onDefault = MCase scrut (lb "ds" ["int"] 40)
  (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] onOne
  , MstgAlt MDefaultAlt [] onDefault ]
lt :: String -> Integer -> MstgExpr
lt n o = MOp (MPrimOp "<#") [MVarArg (lid n o), lit "1"] [MstgRep "int"] Nothing
eq1 :: MstgExpr
eq1 = MOp (MPrimOp "==#") [MVarArg (lid "i" 20), lit "1"] [MstgRep "int"] Nothing
selfApp :: MstgExpr
selfApp = MApp (lid "check" 21)
  [MVarArg (lid "i" 20)]
-- $j (body @qr@ over the entry formal @msw@), $j1 (tail-jumps $j),
-- recursive @check@ referring to both -- the BigNat shape.
jBind, j1Bind, checkBind :: MstgBind
jBind = MstgBind (lb "$j" pair 22) (closure "jumped-to" [] [] qr pair)
j1Bind = MstgBind (lb "$j1" pair 23)
  (closure "jumped-to" [lid "$j" 22] [] (MVar (lid "$j" 22)) pair)
checkBody :: MstgExpr -> MstgExpr
checkBody onJ = intCase (lt "i" 20) (MApp (lid "$j1" 23) [])
  (intCase eq1 onJ selfApp)
checkBind = MstgBind (lb "check" ["lifted"] 21)
  (closure "jumped-to" [lid "check" 21, lid "$j1" 23, lid "$j" 22]
    [lb "i" ["int"] 20] (checkBody (MApp (lid "$j" 22) [])) pair)
-- Same binds, but @check@ uses $j as an argument (escape).
checkBindEscape :: MstgBind
checkBindEscape = MstgBind (lb "check" ["lifted"] 21)
  (closure "jumped-to" [lid "check" 21, lid "$j" 22] [lb "i" ["int"] 20]
    (checkBody (MApp (lid "check" 21) [MVarArg (lid "$j" 22)])) pair)
-- $j referring to itself (recursive join).
jSelfBind :: MstgBind
jSelfBind = MstgBind (lb "$j" pair 22)
  (closure "jumped-to" [] [] (MVar (lid "$j" 22)) pair)
-- $j referring to a younger binding @late@ outside its scope.
jLateBind :: MstgBind
jLateBind = MstgBind (lb "$j" pair 22)
  (closure "jumped-to" [] []
    (MOp (MPrimOp "quotRemInt#") [MVarArg (lid "late" 24), lit "10"]
      (map MstgRep ["int", "int"]) Nothing) pair)
lateBind :: MstgBind
lateBind = MstgBind (lb "late" ["word"] 24)
  (MThunk (MLit (NumberLit "word" "7")))
entryArgs :: [MstgBinder]
entryArgs = [lb "msw" ["word"] 10, lb "imax" ["word"] 11]
modPair :: [MstgBind] -> MstgBind -> MstgModule
modPair binds chk = MstgModule
  { mstgUnit = "main", mstgName = "LexjoinCheck", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] Nothing)
      (closure "reentrant" [] entryArgs body pair)] ] }
  where
    body = MLetNoEscape False binds
      (MLetNoEscape True [chk] (MApp (lid "check" 21) [lit "2"]))
-- Void join $j2 captured by recursive @go@ -- the Backend.Native shape.
j2Bind, goBind :: MstgBind
j2Bind = MstgBind (lb "$j2" [] 25)
  (closure "jumped-to" [] [] (MOp (MPrimOp "yield#") [MVarArg (lid "st" 26)] [] Nothing) [])
goBind = MstgBind (lb "go" ["lifted"] 27)
  (closure "jumped-to" [] [lb "n" ["int"] 28]
    (intCase (lt "n" 28) (MApp (lid "$j2" 25) [])
      (MApp (lid "go" 27) [MVarArg (lid "n" 28)])) [])
modVoid :: MstgModule
modVoid = MstgModule
  { mstgUnit = "main", mstgName = "LexjoinCheck", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] Nothing)
      (closure "reentrant" [] [lb "st" [] 26, lb "i" ["int"] 31] body [])] ] }
  where
    body = MLetNoEscape False [j2Bind]
      (MLetNoEscape True [goBind] (MApp (lid "go" 27) [MVarArg (lid "i" 31)]))
run :: MstgModule -> Either String ()
run m = () <$ lowerProductionArchive [m]
main :: IO ()
main = do
  let failCheck why = hPutStrLn stderr why >> exitFailure
      ok label res = case res of
        Right () -> pure ()
        Left why -> failCheck (label ++ ": " ++ why)
      rejects label needle res = unless (either (isInfixOf needle) (const False) res)
        (failCheck (label ++ ": expected " ++ needle ++ ", got " ++ show res))
  ok "pair-regression" (run (modPair [jBind, j1Bind] checkBind))
  ok "void-regression" (run modVoid)
  rejects "join-escape" "join escapes as an argument"
    (run (modPair [jBind, j1Bind] checkBindEscape))
  rejects "recursive-join" "captures itself"
    (run (modPair [jSelfBind, j1Bind] checkBind))
  rejects "out-of-scope" "out-of-scope"
    (run (modPair [jLateBind, lateBind, j1Bind] checkBind))
