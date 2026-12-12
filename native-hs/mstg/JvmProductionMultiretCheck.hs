-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for multi-physical-result @MMultiAlt@ lowering
-- (slot multiret): (R) two-lane @(#,#)@ / void @(# #)@ con and app
-- scrutinees were refused as staged single-physical shapes;
-- (+) mixed word\\/ref lanes, erased-vs-logical void actuals,
-- @MUnboxedReturn@, solo\\/var\\/primop singles; (-) arity, sum,
-- lit\\/default, con\\/table\\/lane mismatches, non-token void
-- actuals, unknown\\/wrong callee reps and nested scrutinees
-- refuse fail-closed. Via 'lowerProductionProgram' only.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionMultiretCheck.hs (not run this wave).
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "MultiretCheck"
entryName :: String
entryName = moduleName ++ ".launch"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
tyId :: MstgIdent
tyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing
conD :: String -> MstgIdent
conD n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" n Nothing Nothing
soloCon, pairCon, voidCon, bootICon :: MstgIdent
soloCon = conD "MkSolo#"; pairCon = conD "(#,#)"; voidCon = conD "(##)"; bootICon = conD "I#"
xId, sId, fId, gId, yId, zId :: MstgIdent
xId = loc "x" 1; sId = loc "s" 2; fId = loc "f" 3; gId = loc "g" 5
yId = loc "y" 4; zId = loc "z" 6
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fun :: [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun args res body = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
callee :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
callee n args res body = MstgBind (MstgBinder (top n) [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "caf" [] args body (Just (map MstgRep res)) Nothing)
pairFun, voidFun, mixedFun, refFun :: MstgBind
pairFun = callee "pairf" [b "x" ["int"] 1] ["int", "int"] (MCon pairCon [MVarArg xId, MVarArg xId])
voidFun = callee "voidf" [] [] (MUnboxedReturn voidCon [])
mixedFun = callee "mixedf" [b "x" ["int"] 1, b "y" ["lifted"] 4] ["int", "lifted"]
  (MCon pairCon [MVarArg xId, MVarArg yId])
refFun = callee "reff" [b "y" ["lifted"] 4] ["lifted", "lifted"] (MCon pairCon [MVarArg yId, MVarArg yId])
tupleCons :: Integer -> [MstgDataCon]
tupleCons pairArity =
  [ MstgDataCon soloCon tyId 1 1 (UnboxedLayout "tuple")
  , MstgDataCon pairCon tyId 1 pairArity (UnboxedLayout "tuple")
  , MstgDataCon voidCon tyId 1 0 (UnboxedLayout "tuple") ]
mkMod :: [MstgDataCon] -> [MstgBind] -> MstgModule
mkMod cons binds = MstgModule { mstgUnit = unitName, mstgName = moduleName
  , mstgTarget = "jvm25", mstgJstgVersion = "3.0", mstgHeader = []
  , mstgAdvisory = [], mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }
launch :: MstgBind
launch = callee "launch" [b "x" ["int"] 1] ["int"] (MVar xId)
runC :: [MstgDataCon] -> [MstgBind] -> Either String ()
runC cons binds = case lowerProductionProgram [mkMod cons (launch : binds)] entryName of
  Left w -> Left w; Right _ -> Right ()
run :: MstgExpr -> [MstgBinder] -> [String] -> Either String ()
run body args res = runC (tupleCons 2) [fun args res body]
runBad :: MstgExpr -> [MstgBinder] -> [String] -> Either String ()
runBad body args res = runC (tupleCons 7) [fun args res body]
isR :: Either String () -> Bool
isR (Right _) = True; isR (Left _) = False
bad :: String -> Either String () -> Bool
bad needle o = case o of Left w -> needle `isInfixOf` w; Right () -> False
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
plus1 :: MstgIdent -> MstgExpr
plus1 v = MOp (MPrimOp "+#") [MVarArg v, intL "1"] [MstgRep "int"] Nothing
add2 :: MstgExpr
add2 = MOp (MPrimOp "+#") [MVarArg fId, MVarArg gId] [MstgRep "int"] Nothing
iB, gB, vB, lB, zB :: MstgBinder
iB = b "f" ["int"] 3; gB = b "g" ["int"] 5; vB = b "s" [] 2
lB = b "y" ["lifted"] 4; zB = b "z" ["lifted"] 6
xA, sA, yA :: [MstgBinder]
xA = [b "x" ["int"] 1]; sA = [b "s" ["void"] 2, b "x" ["int"] 1]; yA = [b "y" ["lifted"] 4]
mc :: MstgExpr -> MstgIdent -> [MstgBinder] -> Integer -> MstgExpr -> MstgExpr
mc scrut c bs ar body = MCase scrut (b "ds" ["int"] 9) (MMultiAlt ar) [MstgAlt (MDataAlt c) bs body]
lit41 :: MstgExpr
lit41 = MLit (NumberLit "int" "41")
checks :: [(String, Bool)]
checks =
  [ ("R-two-con", isR (run (mc (MCon pairCon [intL "1", intL "2"]) pairCon [iB, gB] 2 add2) [] ["int"]))
  , ("R-two-unboxedret", isR (run (mc (MUnboxedReturn pairCon [intL "1", intL "2"]) pairCon [iB, gB] 2 add2) [] ["int"]))
  , ("R-void-con", isR (run (mc (MCon voidCon []) voidCon [] 0 lit41) [] ["int"]))
  , ("R-void-app", isR (runC (tupleCons 2) [voidFun, fun [] ["int"] (mc (MApp (top "voidf") []) voidCon [] 0 lit41)]))
  , ("R-app-pair", isR (runC (tupleCons 2) [pairFun, fun xA ["int"] (mc (MApp (top "pairf") [MVarArg xId]) pairCon [iB, gB] 2 add2)]))
  , ("R-app-mixed", isR (runC (tupleCons 2) [mixedFun, fun [b "x" ["int"] 1, lB] ["int"] (mc (MApp (top "mixedf") [MVarArg xId, MVarArg yId]) pairCon [iB, lB] 2 (plus1 fId))]))
  , ("R-app-ref2", isR (runC (tupleCons 2) [refFun, fun yA ["lifted"] (mc (MApp (top "reff") [MVarArg yId]) pairCon [lB, zB] 2 (MVar zId))]))
  , ("+state-logical", isR (run (mc (MCon pairCon [MVarArg sId, MVarArg xId]) pairCon [vB, iB] 2 (plus1 fId)) sA ["int"]))
  , ("+state-erased-actual", isR (run (mc (MCon pairCon [MVarArg xId]) pairCon [vB, iB] 2 (plus1 fId)) xA ["int"]))
  , ("+solo-con", isR (run (mc (MCon soloCon [intL "41"]) soloCon [iB] 1 (plus1 fId)) [] ["int"]))
  , ("+var-scrut", isR (run (mc (MVar xId) soloCon [iB] 1 (plus1 fId)) xA ["int"]))
  , ("+op-single", isR (run (mc (MOp (MPrimOp "+#") [MVarArg xId, intL "1"] [MstgRep "int"] Nothing) soloCon [iB] 1 (plus1 fId)) xA ["int"]))
  , ("-arity-mismatch", bad "disagrees with" (run (mc (MCon soloCon [intL "1"]) soloCon [iB] 2 (plus1 fId)) [] ["int"]))
  , ("-unboxed-sum", bad "unboxed-sum" (run (MCase (MCon soloCon [intL "1"]) (b "ds" ["int"] 9) (MMultiAlt 1) [MstgAlt (MDataAlt soloCon) [iB] (plus1 fId), MstgAlt (MDataAlt soloCon) [iB] (plus1 fId)]) [] ["int"]))
  , ("-lit-alt", bad "literal alternative" (run (MCase (MCon soloCon [intL "1"]) (b "ds" ["int"] 9) (MMultiAlt 1) [MstgAlt (MLitAlt (NumberLit "int" "1")) [] (plus1 fId)]) [] ["int"]))
  , ("-default-alt", bad "default alternative" (run (MCase (MCon soloCon [intL "1"]) (b "ds" ["int"] 9) (MMultiAlt 1) [MstgAlt (MDataAlt soloCon) [iB] (plus1 fId), MstgAlt MDefaultAlt [] (plus1 fId)]) [] ["int"]))
  , ("-con-mismatch", bad "disagrees with alternative" (run (mc (MCon pairCon [intL "1", intL "2"]) soloCon [iB] 1 (plus1 fId)) [] ["int"]))
  , ("-boxed-con", bad "boxed constructor" (run (mc (MCon bootICon [intL "1"]) bootICon [iB] 1 (plus1 fId)) [] ["int"]))
  , ("-tuple-table", bad "tuple rep arity" (runBad (mc (MCon pairCon [intL "1", intL "2"]) pairCon [iB, gB] 2 add2) [] ["int"]))
  , ("-void-nontoken", bad "non-state-token" (run (mc (MCon pairCon [MVarArg xId, MVarArg xId]) pairCon [vB, iB] 2 (plus1 fId)) xA ["int"]))
  , ("-actual-arity", bad "multi scrutinee arity mismatch" (run (mc (MCon pairCon [intL "1"]) pairCon [iB, gB] 2 add2) [] ["int"]))
  , ("-app-rep-mismatch", bad "do not disambiguate" (runC (tupleCons 2) [pairFun, fun xA ["int"] (mc (MApp (top "pairf") [MVarArg xId]) soloCon [iB] 1 (plus1 fId))]))
  , ("R-lexical-callback", isR (run (mc (MApp yId [MVarArg xId]) soloCon [iB] 1 (plus1 fId)) (xA ++ yA) ["int"]))
  , ("+callback-pair", isR (run (mc (MApp yId [MVarArg xId]) pairCon [iB, gB] 2 add2) (xA ++ yA) ["int"]))
  , ("-callback-addr", bad "non-lifted multi callee" (run (mc (MApp yId [MVarArg xId]) soloCon [iB] 1 (plus1 fId)) (xA ++ [b "y" ["addr"] 4]) ["int"]))
  , ("-app-missing-reps", bad "missing disambiguation" (run (mc (MApp (top "nope") [MVarArg xId]) soloCon [iB] 1 (plus1 fId)) xA ["int"]))
  , ("-op-multi", bad "multi primop scrutinee" (run (mc (MOp (MPrimOp "+#") [MVarArg xId, intL "1"] [MstgRep "int", MstgRep "int"] Nothing) pairCon [iB, gB] 2 add2) xA ["int"]))
  , ("+nested-scrut", isR (run (mc (MCase (MVar xId) (b "ds" ["int"] 9) (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] (MVar xId)]) soloCon [iB] 1 (plus1 fId)) xA ["int"]))
  , ("-nested-scrut-lane", bad "variable lane mismatch" (run (mc (MCase (MVar xId) (b "ds" ["int"] 9) (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] (MVar xId)]) soloCon [lB] 1 (MVar yId)) xA ["lifted"]))
  , ("-lane-mismatch", bad "reference argument is a word" (run (mc (MVar xId) soloCon [lB] 1 (MVar yId)) xA ["lifted"]))
  , ("-bad-rep", bad "bogus" (run (mc (MCon soloCon [intL "1"]) soloCon [b "f" ["bogus"] 3] 1 (plus1 fId)) [] ["int"]))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionMultiretCheck: " ++ show (length checks) ++ " checks passed")
