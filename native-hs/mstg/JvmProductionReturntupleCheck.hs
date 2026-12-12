-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for single-physical-result @MMultiAlt@ lowering
-- (slot returntuple): (R) @MkSolo#@ destructure over a literal
-- scrutinee was refused as an unboxed sum; (+) void-erased fields,
-- primop\\/var\\/app scrutinees and a lifted solo field; (-)
-- two\\/zero physical lanes, arity and rep mismatches, sum\\/lit\\/
-- default ambiguities, omitted\\/wrong scrutinee reps and incompatible nested
-- scrutinees refuse fail-closed. Via 'lowerProductionProgram' only.
-- The tested bind is a non-entry worker (every top-level bind is
-- lowered); 'runBinds' appends the canonical @Int# -> Int#@ entry
-- 'lowerProductionProgram' requires, so its entry-shape gate cannot
-- preempt the multi-case diagnostics above.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionReturntupleCheck.hs (not run this wave).
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "ReturntupleCheck"
entryName :: String
entryName = moduleName ++ ".entry"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon, pairCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
pairCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(#,#)" Nothing Nothing
xId, sId, fId, yId :: MstgIdent
xId = loc "x" 1; sId = loc "s" 2; fId = loc "f" 3; yId = loc "y" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fun :: [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun args res body = MstgBind (MstgBinder (top "worker") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
fBind :: MstgBind
fBind = MstgBind (MstgBinder (top "f") [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "caf" [] [b "x" ["int"] 1] (MVar xId) (Just [MstgRep "int"]) Nothing)
entryBind :: MstgBind
entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] [b "x" ["int"] 1] (plus1 xId) (Just [MstgRep "int"]) Nothing)
mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule { mstgUnit = unitName, mstgName = moduleName
  , mstgTarget = "jvm25", mstgJstgVersion = "3.0", mstgHeader = []
  , mstgAdvisory = [], mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }
runBinds :: [MstgBind] -> Either String ()
runBinds binds = case lowerProductionProgram [mkMod (binds ++ [entryBind])] entryName of
  Left w -> Left w; Right _ -> Right ()
run :: MstgExpr -> [MstgBinder] -> [String] -> Either String ()
run body args res = runBinds [fun args res body]
isR :: Either String () -> Bool
isR (Right _) = True; isR (Left _) = False
bad :: String -> Either String () -> Bool
bad needle o = case o of Left w -> needle `isInfixOf` w; Right () -> False
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
plus1 :: MstgIdent -> MstgExpr
plus1 v = MOp (MPrimOp "+#") [MVarArg v, intL "1"] [MstgRep "int"] Nothing
iB, vB, lB :: MstgBinder
iB = b "f" ["int"] 3; vB = b "s" [] 2; lB = b "y" ["lifted"] 4
xA, sA :: [MstgBinder]
xA = [b "x" ["int"] 1]; sA = [b "s" ["void"] 2, b "x" ["int"] 1]
solo :: MstgExpr -> [MstgBinder] -> Integer -> MstgExpr -> MstgExpr
solo scrut bs ar body = MCase scrut (b "ds" ["int"] 9) (MMultiAlt ar)
  [MstgAlt (MDataAlt soloCon) bs body]
body1 :: MstgExpr
body1 = plus1 fId
checks :: [(String, Bool)]
checks =
  [ ("R-solo-lit", isR (run (solo (MCon soloCon [intL "41"]) [iB] 1 body1) [] ["int"]))
  , ("+void-erased", isR (run
      (MCase (MCon pairCon [MVarArg sId, MVarArg xId]) (b "ds" ["int"] 9) (MMultiAlt 2)
        [MstgAlt (MDataAlt pairCon) [vB, iB] body1]) sA ["int"]))
  , ("+primop-scrut", isR (run (solo (MOp (MPrimOp "+#") [MVarArg xId, intL "1"] [MstgRep "int"] Nothing) [iB] 1 body1) xA ["int"]))
  , ("+var-scrut", isR (run (solo (MVar xId) [iB] 1 body1) xA ["int"]))
  , ("+app-scrut", isR (runBinds [fBind, fun xA ["int"] (solo (MApp (top "f") [MVarArg xId]) [iB] 1 body1)]))
  , ("+lifted-solo", isR (run (solo (MCon soloCon [MVarArg yId]) [lB] 1 (MVar yId)) [b "y" ["lifted"] 4] ["lifted"]))
  , ("+two-physical", isR (run
      (MCase (MCon pairCon [intL "1", intL "2"]) (b "ds" ["int"] 9) (MMultiAlt 2)
        [MstgAlt (MDataAlt pairCon) [iB, b "g" ["int"] 5] body1]) [] ["int"]))
  , ("-zero-physical-unbound", bad "unbound variable" (run (solo (MCon soloCon [MVarArg sId]) [vB] 1 body1) sA ["int"]))
  , ("-arity-mismatch", bad "disagrees with" (run (solo (MCon soloCon [intL "1"]) [iB] 2 body1) [] ["int"]))
  , ("-unboxed-sum", bad "unboxed-sum" (run
      (MCase (MCon soloCon [intL "1"]) (b "ds" ["int"] 9) (MMultiAlt 1)
        [MstgAlt (MDataAlt soloCon) [iB] body1, MstgAlt (MDataAlt soloCon) [iB] body1]) [] ["int"]))
  , ("-lit-alt", bad "literal alternative" (run
      (MCase (MCon soloCon [intL "1"]) (b "ds" ["int"] 9) (MMultiAlt 1)
        [MstgAlt (MLitAlt (NumberLit "int" "1")) [] body1]) [] ["int"]))
  , ("-default-alt", bad "default alternative" (run
      (MCase (MCon soloCon [intL "1"]) (b "ds" ["int"] 9) (MMultiAlt 1)
        [MstgAlt (MDataAlt soloCon) [iB] body1, MstgAlt MDefaultAlt [] body1]) [] ["int"]))
  , ("-bad-rep", bad "bogus" (run (solo (MCon soloCon [intL "1"]) [b "f" ["bogus"] 3] 1 body1) [] ["int"]))
  , ("-multi-rep-binder", bad "multi-rep binder" (run (solo (MCon soloCon [intL "1"]) [b "f" ["int", "int"] 3] 1 body1) [] ["int"]))
  , ("-op-omitted-reps", bad "do not disambiguate" (run (solo (MOp (MPrimOp "+#") [MVarArg xId, intL "1"] [] Nothing) [iB] 1 body1) xA ["int"]))
  , ("-op-wrong-rep", bad "do not disambiguate" (run (solo (MOp (MPrimOp "+#") [MVarArg xId, intL "1"] [MstgRep "word64"] Nothing) [iB] 1 body1) xA ["int"]))
  , ("-con-mismatch", bad "disagrees with alternative" (run (solo (MCon pairCon [intL "1"]) [iB] 1 body1) [] ["int"]))
  , ("-void-nontoken", bad "non-state-token" (run
      (MCase (MCon pairCon [MVarArg xId, MVarArg xId]) (b "ds" ["int"] 9) (MMultiAlt 2)
        [MstgAlt (MDataAlt pairCon) [vB, iB] body1]) xA ["int"]))
  , ("-app-missing-reps", bad "missing disambiguation" (run (solo (MApp (top "nope") [MVarArg xId]) [iB] 1 body1) xA ["int"]))
  , ("+nested-scrut", isR (run (solo (MCase (MVar xId) (b "ds" ["int"] 9) (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] (MVar xId)]) [iB] 1 body1) xA ["int"]))
  , ("-nested-scrut", bad "variable lane mismatch" (run (solo (MCase (MVar xId) (b "ds" ["int"] 9) (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] (MVar xId)]) [lB] 1 (MVar yId)) xA ["lifted"]))
  , ("-lane-mismatch", bad "reference argument is a word" (run (solo (MVar xId) [lB] 1 (MVar yId)) xA ["lifted"]))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionReturntupleCheck: " ++ show (length checks) ++ " checks passed")
