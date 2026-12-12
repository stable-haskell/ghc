-- SPDX-License-Identifier: Apache-2.0
-- | GHC.Internal.Data.Typeable.Internal.$mFun uses nested word comparisons
-- and a local jump to forward a polymorphic result through captured
-- continuations. Check both sides of lambda lifting. Shadowed continuations
-- and an unproven global tail must still refuse result inference.
module Main (main) where
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import JvmProductionLower (lowerProductionArchive)
import MstgAst
import MstgOptGeneral (lambdaLift)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
u, modName :: String
u = "ghc-internal"; modName = "GHC.Internal.Data.Typeable.Internal"
qin :: String -> String -> String -> MstgIdent
qin m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
bnd :: MstgIdent -> String -> MstgBinder
bnd i r = MstgBinder i [MstgRep r] Nothing
clos :: String -> [MstgIdent] -> [MstgBinder] -> MstgExpr -> MstgRhs
clos upd free args body = MClosure upd "current" free args body Nothing Nothing
scrutId, contId, failId, fail1Id, voidBId, wildId, wild1Id, wild2Id :: MstgIdent
scrutId = loc "scrut" 1; contId = loc "cont" 2; failId = loc "fail" 3
fail1Id = loc "fail1" 4; voidBId = loc "void" 5; wildId = loc "wild" 6
wild1Id = loc "wild" 7; wild2Id = loc "wild" 8
bxId, dsId :: Integer -> MstgIdent
bxId o = loc ("bx" ++ show o) (10 + o); dsId o = loc ("ds" ++ show o) (20 + o)
jId :: MstgIdent
jId = loc "$j" 40
lwId, lw1Id, ghostId, voidId, bFun1Id :: MstgIdent
lwId = loc "lwild" 41; lw1Id = loc "lwild1" 42
ghostId = qin "Ghost" "v" "g"
voidId = qin "GHC.Internal.Types" "v" "(##)"
bFun1Id = qin modName "v" "$bFun1"
tyId, trFunId, trTyId, trAppId :: MstgIdent
tyId = qin modName "t" "TypeRep"
trFunId = qin modName "d" "TrFun"; trTyId = qin modName "d" "TrTyCon"
trAppId = qin modName "d" "TrApp"
mFun1Id, mFun2Id :: MstgIdent
mFun1Id = qin modName "v" "$mFun1"; mFun2Id = qin modName "v" "$mFun2"
voidArg :: MstgArg
voidArg = MVarArg voidId
failApp :: MstgExpr
failApp = MApp fail1Id [voidArg]
fail1Bind :: MstgBind
fail1Bind = MstgBind (bnd fail1Id "lifted")
  (clos "jumped-to" [failId] [MstgBinder voidBId [] Nothing]
     (MApp failId [voidArg]))
wordCase :: MstgIdent -> MstgIdent -> MstgIdent -> MstgExpr -> MstgExpr -> MstgExpr
wordCase a b lw def lit = MCase
  (MOp (MPrimOp "eqWord64#") [MVarArg a, MVarArg b] [MstgRep "int"] Nothing)
  (bnd lw "int") (MPrimAlt (MstgRep "int"))
  [MstgAlt MDefaultAlt [] def, MstgAlt (MLitAlt (NumberLit "int" "1")) [] lit]
jBind :: Int -> MstgBind
jBind v = MstgBind (bnd jId "lifted")
  (clos "jumped-to" [dsId 5, dsId 6, contId, fail1Id, bxId 3, bxId 2]
     [bnd (bxId 4) "word64", bnd (bxId 5) "word64"] body)
  where
    defAlt | v == 1 = MstgAlt MDefaultAlt [bnd fail1Id "int"] (MApp fail1Id [voidArg])
           | otherwise = MstgAlt MDefaultAlt [] failApp
    contApp = MApp contId [MVarArg mFun2Id, MVarArg mFun1Id,
                    MVarArg (dsId 5), MVarArg (dsId 6)]
    inner = wordCase (bxId 3) (bxId 5) lw1Id failApp
              (if v == 3 then MApp ghostId [voidArg] else contApp)
    outer = MCase
      (MOp (MPrimOp "eqWord64#") [MVarArg (bxId 2), MVarArg (bxId 4)]
         [MstgRep "int"] Nothing)
      (bnd lwId "int") (MPrimAlt (MstgRep "int"))
      [defAlt, MstgAlt (MLitAlt (NumberLit "int" "1")) [] inner]
    body | v == 2 = MLet False
             [MstgBind (bnd contId "int") (MSingleEntry (MLit (NumberLit "int" "1")))] outer
         | otherwise = outer
mFunBody :: Int -> MstgExpr
mFunBody v = MLet False [fail1Bind]
  (MCase (MApp scrutId []) (bnd wildId "lifted") (MAlgAlt tyId)
    [ MstgAlt MDefaultAlt [] failApp
    , MstgAlt (MDataAlt trFunId) fields5
        (MCase (MApp bFun1Id []) (bnd wild1Id "lifted") (MAlgAlt tyId)
          [ MstgAlt (MDataAlt trTyId) fields5'
              (MLet False [jBind v]
                (MCase (MApp (dsId 4) []) (bnd wild2Id "lifted") (MAlgAlt tyId)
                  [ MstgAlt (MDataAlt trTyId) fields5'' jApp
                  , MstgAlt (MDataAlt trAppId) fields5'' jApp ])) ]) ])
  where
    fields5 = [bnd (bxId 0) "word64", bnd (bxId 1) "word64",
               bnd (dsId 4) "lifted", bnd (dsId 5) "lifted", bnd (dsId 6) "lifted"]
    fields5' = [bnd (bxId 2) "word64", bnd (bxId 3) "word64",
                bnd (dsId 7) "lifted", bnd (dsId 8) "lifted", bnd (dsId 9) "lifted"]
    fields5'' = [bnd (bxId 4) "word64", bnd (bxId 5) "word64",
                 bnd (dsId 10) "lifted", bnd (dsId 11) "lifted", bnd (dsId 12) "lifted"]
    jApp = MApp jId [MVarArg (bxId 4), MVarArg (bxId 5)]
con :: String -> String -> Integer -> Integer -> [String] -> MstgDataCon
con ty n tag arity reps = MstgDataCon (qin modName "d" n) (qin modName "t" ty)
  tag arity (FieldReps (map MstgRep reps))
wordFields :: [String]
wordFields = ["word64", "word64", "lifted", "lifted", "lifted"]
topBind :: MstgIdent -> MstgRhs -> MstgBind
topBind i rhs = MstgBind (MstgBinder i [MstgRep "lifted"] (Just True)) rhs
mkMod :: Int -> MstgModule
mkMod v = (MstgModule u modName "jvm25" "3.0" [] []
  [con "TypeRep" "TrTyCon" 2 5 wordFields, con "TypeRep" "TrApp" 3 5 wordFields,
   con "TypeRep" "TrFun" 4 5 wordFields,
   MstgDataCon (qin "GHC.Internal.Types" "d" "Eq#") (qin "GHC.Internal.Types" "t" "Eq#") 1 0 (FieldReps []),
   MstgDataCon (qin "GHC.Internal.Types" "d" "HEq#") (qin "GHC.Internal.Types" "t" "HEq#") 1 0 (FieldReps [])]
  [MstgTyCon tyId [(trTyId, 2), (trAppId, 3), (trFunId, 4)]]
  [MstgExternal voidId 0 "absent" "other" (Just []) Nothing]
  [MBindGroup False
    [ topBind mFun2Id (MConRhs "dont-care" (qin "GHC.Internal.Types" "d" "Eq#") [] Nothing)
    , topBind mFun1Id (MConRhs "dont-care" (qin "GHC.Internal.Types" "d" "HEq#") [] Nothing)
    -- The real module owns this lifted CAF. Keep the scrutinee local
    -- rather than inventing an unresolved import from the same module.
    , topBind bFun1Id (MClosure "updatable" "current" [] []
        (MCon trTyId [MLitArg (NumberLit "word64" "0"), MLitArg (NumberLit "word64" "1"),
                        MVarArg mFun1Id, MVarArg mFun2Id, MVarArg mFun1Id]
             ) (Just [MstgRep "lifted"]) Nothing)
    , topBind (qin modName "v" "$mFun")
        (clos "reentrant" [] [bnd scrutId "lifted", bnd contId "lifted", bnd failId "lifted"]
           (mFunBody v)) ]])
runLifted :: Int -> Either String ([(String, BS.ByteString)], BS.ByteString)
runLifted v = lowerProductionArchive [lambdaLift (mkMod v)]
runRaw :: Int -> Either String ([(String, BS.ByteString)], BS.ByteString)
runRaw v = lowerProductionArchive [mkMod v]
lowers :: Either String ([(String, BS.ByteString)], BS.ByteString) -> Bool
lowers (Right (classes, jar)) = not (null classes) && BS.length jar > 0
lowers (Left _) = False
uninf :: Either String a -> Bool
uninf (Left why) = "uninferrable result reps" `isInfixOf` why
uninf (Right _) = False
checks :: [(String, Bool)]
checks =
  [ ("R-mFun-exact-after-lambdaLift", lowers (runLifted 0))
  , ("+-mFun-exact-unlifted", lowers (runRaw 0))
  , ("-j-arm-shadows-fail1", uninf (runLifted 1))
  , ("-j-let-shadows-cont", uninf (runLifted 2))
  , ("-j-unknown-global-tail", uninf (runLifted 3)) ]
main :: IO ()
main = do
  forM_ [runLifted 0, runRaw 0] $ \r -> case r of
    Left msg -> hPutStrLn stderr ("FAIL: " ++ msg)
    Right _ -> pure ()
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionTypecase34Check ok=" ++ show (length checks))
