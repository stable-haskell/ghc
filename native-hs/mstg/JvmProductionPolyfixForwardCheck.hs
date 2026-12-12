-- SPDX-License-Identifier: Apache-2.0
-- | Captured continuations and lexical shadowing in $mFun and withSomeSNat.
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import MstgOptGeneral (lambdaLift)
import JvmProductionLower (ProductionLink (..), lowerProductionProgram)
import qualified LinkMetadata as LM
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
u :: String
u = "ghc-internal"
qin :: String -> String -> String -> MstgIdent
qin m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
bnd :: MstgIdent -> String -> MstgBinder
bnd i r = MstgBinder i [MstgRep r] Nothing
lit0 :: MstgArg
lit0 = MLitArg (NumberLit "int" "0")
lit1 :: MstgArg
lit1 = MLitArg (NumberLit "int" "1")
clos :: String -> [MstgIdent] -> [MstgBinder] -> MstgExpr -> Maybe [MstgRep] -> MstgRhs
clos upd free args body tr = MClosure upd "current" free args body tr Nothing
topBind :: MstgIdent -> MstgRhs -> MstgBind
topBind i rhs = MstgBind (MstgBinder i [MstgRep "lifted"] (Just True)) rhs
mkMod :: String -> [MstgDataCon] -> [MstgBind] -> MstgModule
mkMod m cons binds = MstgModule u m "jvm25" "3.0" [] [] cons [] [] [MBindGroup False binds]
con :: String -> String -> String -> Integer -> Integer -> [String] -> MstgDataCon
con m ty n tag arity reps = MstgDataCon (qin m "d" n) (qin m "t" ty) tag arity (FieldReps (map MstgRep reps))
tnMod :: MstgModule
tnMod = mkMod "GHC.Internal.TypeNats" []
  [topBind (qin "GHC.Internal.TypeNats" "v" "withSomeSNat")
     (clos "reentrant" [] [bnd (loc "n" 0) "lifted", bnd (loc "k" 0) "lifted"]
        (MApp (loc "k" 0) [MVarArg (loc "n" 0)]) Nothing)]
intMod :: MstgModule
intMod = mkMod "GHC.Internal.Bignum.Integer" []
  [topBind (qin "GHC.Internal.Bignum.Integer" "v" "integerToNaturalThrow")
     (clos "reentrant" [] [bnd (loc "x" 0) "lifted"] (MVar (loc "x" 0)) (Just [MstgRep "lifted"]))]
kId, nId, snId, s2Id, sfId, x1Id, ipId, xId, x2Id, n0Id, satId, intTy, justId, nothId, tnWId, intThrowId, scrutId, contId, failId, tId, fail1Id, jId, wildId, lwId, tyTy, trFunId, trTyId, ghostId :: MstgIdent
kId = loc "k" 1; nId = loc "n" 0; snId = loc "sn" 0; s2Id = loc "sat2" 1
sfId = loc "satf" 2; x1Id = loc "x1" 0; ipId = loc "ip" 0; xId = loc "x" 0
x2Id = loc "x2" 0; n0Id = loc "n0" 3; satId = loc "withSomeSNat_sat" 0
intTy = qin "GHC.Internal.TypeLits" "t" "Integer"
justId = qin "GHC.Internal.TypeLits" "d" "Just"
nothId = qin "GHC.Internal.TypeLits" "d" "Nothing"
tnWId = qin "GHC.Internal.TypeNats" "v" "withSomeSNat"
intThrowId = qin "GHC.Internal.Bignum.Integer" "v" "integerToNaturalThrow"
satBody :: Bool -> MstgExpr
satBody True = MLet False [MstgBind (bnd kId "int") (MSingleEntry (MLit (NumberLit "int" "1")))] (MApp kId [MVarArg snId])
satBody False = MLet False [MstgBind (bnd s2Id "lifted") (MConRhs "dont-care" justId [MVarArg snId] Nothing)] (MApp kId [MVarArg s2Id])
satBind :: Bool -> MstgBind
satBind sh = MstgBind (bnd satId "lifted") (clos "reentrant" [kId] [bnd snId "lifted"] (satBody sh) Nothing)
satfBind :: MstgIdent -> MstgBind
satfBind fv = MstgBind (bnd sfId "lifted") (clos "updatable" [fv] [] (MApp intThrowId [MVarArg fv]) (Just [MstgRep "lifted"]))
satTail :: MstgIdent -> Bool -> MstgExpr
satTail fv sh = MLet False [satBind sh] (MLet False [satfBind fv] (MApp tnWId [MVarArg sfId, MVarArg satId]))
nothLet :: MstgExpr -> MstgExpr
nothLet body = MLet False [MstgBind (bnd n0Id "lifted") (MConRhs "dont-care" nothId [] Nothing)] body
tlMod :: Bool -> MstgModule
tlMod shadowK = mkMod "GHC.Internal.TypeLits"
  [ con "GHC.Internal.TypeLits" "Integer" "IS" 1 1 ["int"]
  , con "GHC.Internal.TypeLits" "Integer" "IP" 2 1 ["lifted"]
  , con "GHC.Internal.TypeLits" "Maybe" "Just" 1 1 ["lifted"]
  , con "GHC.Internal.TypeLits" "Maybe" "Nothing" 2 0 [] ]
  [ topBind (qin "GHC.Internal.TypeLits" "v" "withSomeSNat")
      (clos "reentrant" [] [bnd nId "lifted", bnd kId "lifted"]
         (MCase (MVar nId) (bnd x1Id "lifted") (MAlgAlt intTy)
            [ MstgAlt (MDataAlt (qin "GHC.Internal.TypeLits" "d" "IS")) [bnd xId "int"]
                (MCase (MVar xId) (bnd x2Id "int") (MPrimAlt (MstgRep "int"))
                   [ MstgAlt MDefaultAlt [] (nothLet (MApp kId [MVarArg n0Id]))
                   , MstgAlt (MLitAlt (NumberLit "int" "1")) [] (satTail x1Id shadowK) ])
            , MstgAlt (MDataAlt (qin "GHC.Internal.TypeLits" "d" "IP")) [bnd ipId "lifted"] (satTail ipId shadowK)
            , MstgAlt MDefaultAlt [] (nothLet (MApp kId [MVarArg n0Id])) ]) Nothing)
  , topBind (qin "GHC.Internal.TypeLits" "v" "entry")
      (clos "reentrant" [] [bnd (loc "xe" 9) "int"]
         (MOp (MPrimOp "+#") [MVarArg (loc "xe" 9), lit1] [MstgRep "int"] Nothing) (Just [MstgRep "int"])) ]
scrutId = loc "scrut" 1; contId = loc "cont" 2; failId = loc "fail" 3
tId = loc "t" 4; fail1Id = loc "fail1" 5; jId = loc "$j" 6
bxId, dsId :: Integer -> MstgIdent
bxId o = loc "bx" o; dsId o = loc "ds" o
wildId = loc "wild" 7; lwId = loc "lwild" 8
tyTy = qin "GHC.Internal.Data.Typeable.Internal" "t" "TypeRep"
trFunId = qin "GHC.Internal.Data.Typeable.Internal" "d" "TrFun"
trTyId = qin "GHC.Internal.Data.Typeable.Internal" "d" "TrTyCon"
ghostId = qin "Ghost" "v" "g"
fail1Bind :: Int -> MstgBind
fail1Bind 1 = MstgBind (bnd fail1Id "lifted") (clos "jumped-to" [failId] [bnd tId "int"] (MOp (MPrimOp "+#") [MVarArg tId, lit1] [MstgRep "int"] Nothing) (Just [MstgRep "int"]))
fail1Bind _ = MstgBind (bnd fail1Id "lifted") (clos "jumped-to" [failId] [bnd tId "int"] (MApp failId [MVarArg tId]) Nothing)
jArm :: Int -> MstgAlt
jArm 2 = MstgAlt MDefaultAlt [bnd fail1Id "int"] (MApp fail1Id [lit0])
jArm 3 = MstgAlt MDefaultAlt [] (MApp ghostId [lit0])
jArm _ = MstgAlt MDefaultAlt [] (MApp fail1Id [lit0])
jBind :: Int -> MstgBind
jBind v = MstgBind (bnd jId "lifted") (clos "jumped-to" [contId, fail1Id, dsId 8, dsId 9] [bnd (bxId 4) "word64", bnd (bxId 5) "word64"]
     (MCase (MOp (MPrimOp "eqWord64#") [MVarArg (bxId 4), MVarArg (bxId 5)] [MstgRep "int"] Nothing) (bnd lwId "int") (MPrimAlt (MstgRep "int"))
        [ jArm v, MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MApp contId [MVarArg (dsId 8), MVarArg (dsId 9), MVarArg (dsId 8), MVarArg (dsId 9)]) ]) Nothing)
trMod :: Int -> MstgModule
trMod v = mkMod "GHC.Internal.Data.Typeable.Internal"
  [ con "GHC.Internal.Data.Typeable.Internal" "TypeRep" "TrFun" 1 5 ["word64", "word64", "lifted", "lifted", "lifted"]
  , con "GHC.Internal.Data.Typeable.Internal" "TypeRep" "TrTyCon" 2 5 ["word64", "word64", "lifted", "lifted", "lifted"] ]
  [topBind (qin "GHC.Internal.Data.Typeable.Internal" "v" "$mFun")
     (clos "reentrant" [] [bnd scrutId "lifted", bnd contId "lifted", bnd failId "lifted"]
        (MLetNoEscape False [fail1Bind v]
           (MCase (MVar scrutId) (bnd wildId "lifted") (MAlgAlt tyTy)
              [ MstgAlt MDefaultAlt [] (MApp fail1Id [lit0])
              , MstgAlt (MDataAlt trFunId) [bnd (bxId 0) "word64", bnd (bxId 1) "word64", bnd (dsId 4) "lifted", bnd (dsId 5) "lifted", bnd (dsId 6) "lifted"] (MApp contId [MVarArg (dsId 5)])
              , MstgAlt (MDataAlt trTyId) [bnd (bxId 2) "word64", bnd (bxId 3) "word64", bnd (dsId 7) "lifted", bnd (dsId 8) "lifted", bnd (dsId 9) "lifted"]
                  (MLetNoEscape False [jBind v]
                     (MCase (MVar (dsId 7)) (bnd wildId "lifted") (MAlgAlt tyTy)
                        [ MstgAlt MDefaultAlt [] (MApp jId [lit0, lit1])
                        , MstgAlt (MDataAlt trTyId) [bnd (bxId 6) "word64", bnd (bxId 7) "word64", bnd (dsId 10) "lifted", bnd (dsId 11) "lifted", bnd (dsId 12) "lifted"] (MApp jId [lit0, lit1]) ])) ])) Nothing) ]
run :: Bool -> Int -> Either String ProductionLink
run sh v = lowerProductionProgram [tnMod, intMod, tlMod sh, trMod v] "GHC.Internal.TypeLits.entry"
-- The archive driver lifts fail1 while its caller remains nested.
-- Exercise that exact boundary as well as the lexical path above.
lifted :: Int -> Either String ProductionLink
lifted v = lowerProductionProgram
  [tnMod, intMod, tlMod False, lambdaLift (trMod v)] "GHC.Internal.TypeLits.entry"
bindingsOf :: Either String ProductionLink -> Either String [LM.Binding]
bindingsOf (Left why) = Left why
bindingsOf (Right link) = do
  manifests <- mapM (LM.decodeManifest . snd) (plManifests link)
  Right (concatMap LM.manifestBindings manifests)
rowOf :: String -> Either a [LM.Binding] -> Maybe LM.Binding
rowOf _ (Left _) = Nothing
rowOf n (Right rows) = case filter ((== n) . LM.identName . LM.bindingId) rows of { (r : _) -> Just r; [] -> Nothing }
fwdRow :: String -> Int -> Either a [LM.Binding] -> Bool
fwdRow n ar rows = case rowOf n rows of
  Just r -> LM.bindingKind r == LM.KindFunction && LM.bindingArity r == Just ar && LM.bindingResultReps r == Nothing
  Nothing -> False
uninf :: Either String b -> Bool
uninf (Left why) = "uninferrable result reps" `isInfixOf` why
uninf _ = False
okRows :: Either String [LM.Binding]
okRows = bindingsOf (run False 0)
checks :: [(String, Bool)]
checks =
  [ ("R-mFun-j-through-fail1", fwdRow "$mFun" 3 okRows)
  , ("R-lifted-fail1-in-local-join", fwdRow "$mFun" 3 (bindingsOf (lifted 0)))
  , ("+lifted-entry-kept", case rowOf "entry" (bindingsOf (lifted 0)) of
        Just row -> LM.bindingResultReps row == Just ["int"]
        Nothing -> False)
  , ("-lifted-nonforwarder", uninf (lifted 1))
  , ("-lifted-unrelated-tail", uninf (lifted 3))
  , ("R-withSomeSNat-sat", fwdRow "withSomeSNat" 2 okRows)
  , ("+concrete-entry-kept", case rowOf "entry" okRows of { Just r -> LM.bindingResultReps r == Just ["int"]; Nothing -> False })
  , ("-arm-shadowed-fail1", uninf (run False 2))
  , ("-nonforwarder-sibling", uninf (run False 1))
  , ("-let-shadowed-k", uninf (run True 0))
  , ("-unknown-qualified-tail", uninf (run False 3)) ]
main :: IO ()
main = do
  either fail (const (pure ())) okRows
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionPolyfixForwardCheck ok=" ++ show (length checks))
