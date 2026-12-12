-- SPDX-License-Identifier: Apache-2.0
-- | Single-lane nullary joins from GHC.Internal.Bignum.Integer.integerTestBit#
-- and GHC.Internal.Int.$w$cmod. As for multi-result joins, only a tail
-- occurrence is a jump. Passing one as a value must be rejected.
module Main (main) where
import Control.Monad (unless)
import MstgAst
import JvmProductionLower (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, modName :: String
unitName = "ghc-internal"
modName = "WordshapeCheck"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
local :: String -> Int -> MstgIdent
local n ord = MstgIdent Nothing Nothing "v" n Nothing (Just (toInteger ord))
xId, yId, tId, s0Id, s1Id, wId, bId :: MstgIdent
xId = local "x" 0; yId = local "y" 0; tId = local "t" 0
s0Id = local "sat" 0; s1Id = local "sat" 1
wId = local "wild" 0; bId = local "b" 0
binder :: MstgIdent -> String -> MstgBinder
binder i rep = MstgBinder i [MstgRep rep] Nothing
mkMod :: [String] -> MstgExpr -> MstgModule
mkMod resReps body = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind
      (MstgBinder (top "v" "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" []
        [binder xId "word", binder yId "int64"] body
        (Just (map MstgRep resReps)) Nothing)
run :: [String] -> MstgExpr -> Either String ProductionProgram
run resReps body = case lowerProductionArchive [mkMod resReps body] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram modName classes)
isR, isL :: Either String ProductionProgram -> Bool
isR (Right _) = True; isR (Left _) = False
isL (Left _) = True; isL (Right _) = False
wordJoin :: MstgIdent -> String -> MstgExpr -> MstgBind
wordJoin i rep body = MstgBind (binder i rep)
  (MClosure "jumped-to" "dont-care" [] [] body (Just [MstgRep rep]) Nothing)
viaJoin :: String -> MstgExpr -> MstgExpr
viaJoin rep body = MLetNoEscape False [wordJoin tId rep body] (MVar tId)
op :: String -> [MstgArg] -> String -> MstgExpr
op nm args rep = MOp (MPrimOp nm) args [MstgRep rep] Nothing
litI, litW, litW64 :: String -> MstgLit
litI v = NumberLit "int" v
litW v = NumberLit "word" v
litW64 v = NumberLit "int64" v
primCase :: MstgExpr -> MstgBinder -> String -> [(MstgAltCon, [MstgBinder], MstgExpr)] -> MstgExpr
primCase scrut b rep arms =
  MCase scrut b (MPrimAlt (MstgRep rep)) [MstgAlt c bs e | (c, bs, e) <- arms]
-- | Regression shape: @integerTestBit#@ primop-scrutinee chain.
testBitShape :: MstgExpr
testBitShape = primCase (op "and#" [MVarArg xId, MLitArg (litW "63")] "word")
  (binder s0Id "word") "word"
  [ (MDefaultAlt, [],
      primCase (op "word2Int#" [MVarArg s0Id] "int") (binder s1Id "int") "int"
        [ (MDefaultAlt, [],
            primCase (op "and#" [MVarArg s0Id, MVarArg s0Id] "word")
              (binder wId "word") "word"
              [ (MDefaultAlt, [], MLit (litI "0"))
              , (MLitAlt (litW "0"), [], MLit (litI "1")) ])
        , (MLitAlt (litI "1"), [], MVar s1Id) ]) ]
-- | Regression shape: @$w$cmod@ case on the int64 case binder.
cmodShape :: MstgExpr
cmodShape = primCase (MVar yId) (binder s0Id "int64") "int64"
  [ (MDefaultAlt, [], MVar s0Id)
  , (MLitAlt (litW64 "0"), [], MLit (litW64 "7")) ]
checks :: [(String, Bool)]
checks =
  [ ("+case-testbit-shape", isR (run ["int"] (viaJoin "int" testBitShape)))
  , ("+case-cmod-shape", isR (run ["int64"] (viaJoin "int64" cmodShape)))
  , ("+case-scrut-lit", isR (run ["int"] (viaJoin "int"
      (primCase (MLit (litI "1")) (binder s0Id "int") "int"
        [(MDefaultAlt, [], MLit (litI "6")), (MLitAlt (litI "1"), [], MLit (litI "5"))]))))
  , ("+case-arm-binder-alias", isR (run ["word"] (viaJoin "word"
      (primCase (MVar xId) (binder s0Id "word") "word"
        [(MDefaultAlt, [], MVar s0Id), (MLitAlt (litW "3"), [binder bId "word"], MVar bId)]))))
  , ("+case-no-default", isR (run ["int"] (viaJoin "int"
      (primCase (MVar xId) (binder s0Id "word") "word"
        [(MLitAlt (litW "0"), [], MLit (litI "1"))]))))
  , ("+case-let-arm", isR (run ["int"] (viaJoin "int"
      (primCase (MVar xId) (binder s0Id "word") "word"
        [(MDefaultAlt, [], MLetNoEscape False [wordJoin bId "int" (MLit (litI "9"))] (MVar bId))]))))
  , ("-join-escapes-as-argument", isL (run ["int"]
      (MLetNoEscape False [wordJoin tId "int" testBitShape]
        (op "plusInt#" [MVarArg tId, MLitArg (litI "1")] "int"))))
  , ("+word-charge-wrap", isR (run ["int"] (viaJoin "int" (MChargeBytes 0 (MLit (litI "4"))))))
  , ("+case-scrut-tick", isR (run ["int"] (viaJoin "int"
      (primCase (MTick "t" (MVar xId)) (binder s0Id "word") "word"
        [(MDefaultAlt, [], MLit (litI "2"))]))))
    -- (-) a word is neither a closure nor a data constructor.
  , ("-case-app-scrut", isL (run ["int"] (viaJoin "int"
      (primCase (MApp xId []) (binder s0Id "word") "word"
        [(MDefaultAlt, [], MLit (litI "0"))]))))
  , ("-case-tag-scrut", isL (run ["int"] (viaJoin "int"
      (primCase (op "dataToTagSmall#" [MVarArg xId] "int")
        (binder s0Id "int") "int" [(MDefaultAlt, [], MLit (litI "0"))]))))
  , ("-case-app-arm", isL (run ["int"] (viaJoin "int"
      (primCase (MVar xId) (binder s0Id "word") "word"
        [(MDefaultAlt, [], MApp xId [])]))))
    -- (-) alternative admission mirrors the tail word case.
  , ("-case-addr-alt", isL (run ["int"] (viaJoin "int"
      (MCase (MVar xId) (binder s0Id "word") (MPrimAlt (MstgRep "addr"))
        [MstgAlt MDefaultAlt [] (MLit (litI "0"))]))))
  , ("-case-poly-alt", isL (run ["int"] (viaJoin "int"
      (MCase (MVar xId) (binder s0Id "word") MPolyAlt
        [MstgAlt MDefaultAlt [] (MLit (litI "0"))]))))
  , ("-case-data-alt", isL (run ["int"] (viaJoin "int"
      (primCase (MVar xId) (binder s0Id "word") "word"
        [(MDataAlt xId, [], MLit (litI "0")), (MDefaultAlt, [], MLit (litI "1"))]))))
  , ("-case-two-defaults", isL (run ["int"] (viaJoin "int"
      (primCase (MVar xId) (binder s0Id "word") "word"
        [(MDefaultAlt, [], MLit (litI "0")), (MDefaultAlt, [], MLit (litI "1"))]))))
    -- (-) literal bounds stay exact on both scrutinee and arms.
  , ("-case-bad-scrut-lit", isL (run ["int"] (viaJoin "int"
      (primCase (MLit (litI "01")) (binder s0Id "int") "int"
        [(MDefaultAlt, [], MLit (litI "0"))]))))
  , ("-case-floatbits-alt", isL (run ["int"] (viaJoin "int"
      (primCase (MVar xId) (binder s0Id "word") "word"
        [(MDefaultAlt, [], MLit (litI "0")), (MLitAlt (FloatBits "3f800000"), [], MLit (litI "1"))]))))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn "JvmProductionWordshapeCheck: ok"
