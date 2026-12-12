-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for nested @MMultiAlt@ scrutinees (slot multiscrut):
-- (R) a nested prim case returning the single word was refused as a
-- staged shape; (+) nested case\/let\/tick at single-word,
-- single-reference, two-lane and zero-lane shapes re-enter through
-- the typed continuation; (-) lane\/arity mismatches inside the
-- nested scrutinee and unsupported shapes refuse fail-closed.
-- Via 'lowerProductionProgram' only.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionMultiscrutCheck.hs (not run this wave).
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "MultiscrutCheck"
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
soloCon, pairCon, voidCon :: MstgIdent
soloCon = conD "MkSolo#"; pairCon = conD "(#,#)"; voidCon = conD "(##)"
xId, fId, gId, yId, kId :: MstgIdent
xId = loc "x" 1; fId = loc "f" 3; gId = loc "g" 5
yId = loc "y" 4; kId = loc "k" 7
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fun :: [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun args res body = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
callee :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
callee n args res body = MstgBind (MstgBinder (top n) [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "caf" [] args body (Just (map MstgRep res)) Nothing)
tupleCons :: [MstgDataCon]
tupleCons =
  [ MstgDataCon soloCon tyId 1 1 (UnboxedLayout "tuple")
  , MstgDataCon pairCon tyId 1 2 (UnboxedLayout "tuple")
  , MstgDataCon voidCon tyId 1 0 (UnboxedLayout "tuple") ]
mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule { mstgUnit = unitName, mstgName = moduleName
  , mstgTarget = "jvm25", mstgJstgVersion = "3.0", mstgHeader = []
  , mstgAdvisory = [], mstgDataCons = tupleCons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }
launch :: MstgBind
launch = callee "launch" [b "x" ["int"] 1] ["int"] (MVar xId)
run :: MstgExpr -> [MstgBinder] -> [String] -> Either String ()
run body args res = case lowerProductionProgram [mkMod (launch : [fun args res body])] entryName of
  Left w -> Left w; Right _ -> Right ()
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
iB, gB, lB :: MstgBinder
iB = b "f" ["int"] 3; gB = b "g" ["int"] 5; lB = b "y" ["lifted"] 4
xA, yxA :: [MstgBinder]
xA = [b "x" ["int"] 1]; yxA = [lB, b "x" ["int"] 1]
mc :: MstgExpr -> MstgIdent -> [MstgBinder] -> Integer -> MstgExpr -> MstgExpr
mc scrut c bs ar body = MCase scrut (b "ds" ["int"] 9) (MMultiAlt ar) [MstgAlt (MDataAlt c) bs body]
lit41 :: MstgExpr
lit41 = MLit (NumberLit "int" "41")
primCase :: MstgExpr -> MstgExpr
primCase body = MCase (MVar xId) (b "ds" ["int"] 9) (MPrimAlt (MstgRep "int"))
  [MstgAlt MDefaultAlt [] body]
letK :: MstgExpr -> MstgExpr
letK body = MLet False
  [MstgBind (b "k" ["int"] 7) (MSingleEntry (MLit (NumberLit "int" "41")))] body
checks :: [(String, Bool)]
checks =
  [ ("R-nested-prim-solo", isR (run (mc (primCase (MVar xId)) soloCon [iB] 1 (plus1 fId)) xA ["int"]))
  , ("+nested-case-pair", isR (run (mc (primCase (MCon pairCon [intL "1", intL "2"])) pairCon [iB, gB] 2 add2) xA ["int"]))
  , ("+nested-case-ref", isR (run (mc (primCase (MVar yId)) soloCon [lB] 1 (MVar yId)) yxA ["lifted"]))
  , ("+nested-case-void", isR (run (mc (primCase (MUnboxedReturn voidCon [])) voidCon [] 0 lit41) xA ["int"]))
  , ("+nested-let-solo", isR (run (mc (letK (MVar kId)) soloCon [iB] 1 (plus1 fId)) xA ["int"]))
  , ("+nested-letnoescape-solo", isR (run (mc (MLetNoEscape False [MstgBind (b "k" ["int"] 7) (MSingleEntry (MLit (NumberLit "int" "41")))] (MVar kId)) soloCon [iB] 1 (plus1 fId)) xA ["int"]))
  , ("+nested-tick-solo", isR (run (mc (MTick "t" (MVar xId)) soloCon [iB] 1 (plus1 fId)) xA ["int"]))
  , ("+nested-tick-pair", isR (run (mc (MTick "t" (primCase (MCon pairCon [intL "1", intL "2"]))) pairCon [iB, gB] 2 add2) xA ["int"]))
  , ("-nested-case-lane", bad "lane mismatch" (run (mc (primCase (MVar yId)) soloCon [iB] 1 (plus1 fId)) yxA ["int"]))
  , ("-nested-case-arity", bad "lane mismatch" (run (mc (primCase (MVar xId)) pairCon [iB, gB] 2 add2) xA ["int"]))
  , ("-nested-let-lane", bad "lane mismatch" (run (mc (letK (MVar yId)) soloCon [iB] 1 (plus1 fId)) yxA ["int"]))
  , ("-nested-tick-lane", bad "lane mismatch" (run (mc (MTick "t" (MVar yId)) soloCon [iB] 1 (plus1 fId)) yxA ["int"]))
  , ("-lit-scrut-still", bad "unsupported multi scrutinee" (run (mc lit41 soloCon [iB] 1 (plus1 fId)) xA ["int"]))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionMultiscrutCheck: " ++ show (length checks) ++ " checks passed")
