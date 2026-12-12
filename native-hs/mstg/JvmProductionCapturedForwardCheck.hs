-- SPDX-License-Identifier: Apache-2.0
-- | Behavioral triad for captured-local forwarding (slot forwardk)
-- through the public 'lowerProductionProgram' manifest only.
-- (R) Local closures planned standalone, whose every path tail-calls
-- a captured formal\/closure, refused \"uninferrable result reps\":
-- the @withSomeSNat_sat@ shape (@sat sn = k sn@, @k@ captured) and
-- the @$j@ shape (case paths to captured @fail1@ and @cont@) in
-- @GHC.Internal.Data.Typeable.Internal.$mFun@. (+) they now plan
-- transparent @ResForward@ (manifest @bindingResultReps = Nothing@,
-- never @Just []@) and a concrete @Just [\"int\"]@ closure keeps its
-- exact reps. (-) arm-field and let shadowings of the formal, and
-- an unknown global tail, still refuse \"uninferrable result
-- reps\" fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionCapturedForwardCheck.hs (not run
-- this wave: source-only).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (ProductionLink (..), lowerProductionProgram)
import qualified LinkMetadata as LM
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"; modName = "CapturedForwardCheck"
entryName :: String
entryName = modName ++ ".entry"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just modName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
kId, xId, snId, tId, yId :: MstgIdent
kId = loc "k" 1; xId = loc "x" 2; snId = loc "sn" 3
tId = loc "t" 4; yId = loc "y" 5
fail1Id, jId, satId, wildId :: MstgIdent
fail1Id = loc "fail1" 6; jId = loc "j" 7; satId = loc "sat" 8
wildId = loc "wild" 9
ghostId :: MstgIdent
ghostId = MstgIdent (Just "ghost-unit") (Just "Ghost") "v" "g" Nothing Nothing
bnd :: MstgIdent -> String -> MstgBinder
bnd i r = MstgBinder i [MstgRep r] Nothing
args :: [MstgBinder]
args = [bnd kId "lifted", bnd xId "int"]
fx :: MstgExpr
fx = MApp kId [MVarArg xId]
-- | Absent-@type_reps@ closure over the shared @(k:lifted, x:int)@.
fwd :: String -> MstgExpr -> MstgBind
fwd n body = MstgBind (MstgBinder (top n) [] Nothing)
  (MClosure "reentrant" "current" [] args body Nothing Nothing)
locals :: MstgExpr
locals =
  let sat = MstgBind (bnd satId "lifted")
        (MClosure "reentrant" "current" [kId] [bnd snId "lifted"]
           (MApp kId [MVarArg snId]) Nothing Nothing)
      fail1 = MstgBind (bnd fail1Id "lifted")
        (MClosure "reentrant" "current" [kId] [bnd tId "int"]
           (MApp kId [MVarArg tId]) Nothing Nothing)
      jcase = MCase (MVar yId) (bnd wildId "int") (MPrimAlt (MstgRep "int"))
        [ MstgAlt MDefaultAlt [] (MApp fail1Id [MVarArg yId])
        , MstgAlt (MLitAlt (NumberLit "int" "1")) []
            (MApp kId [MVarArg yId]) ]
      j = MstgBind (bnd jId "lifted")
        (MClosure "reentrant" "current" [kId, fail1Id] [bnd yId "int"]
           jcase Nothing Nothing)
  in -- sat alone (R1), then fail1+j nested (R2); both lets planned
     -- standalone before the tail @k x@ body is lowered.
     MLet False [sat] (MLet False [fail1, j] fx)
armShadow :: MstgExpr
armShadow = MCase (MVar xId) (bnd wildId "int") (MPrimAlt (MstgRep "int"))
  [MstgAlt MDefaultAlt [bnd kId "int"] fx]
letShadow :: MstgExpr
letShadow = MLet False
  [MstgBind (bnd kId "int") (MSingleEntry (MLit (NumberLit "int" "1")))] fx
entryBind :: MstgBind
entryBind = MstgBind (MstgBinder (top "entry") [] Nothing)
  (MClosure "reentrant" "current" []
     [bnd xId "int"]
     (MOp (MPrimOp "+#") [MVarArg xId, MLitArg (NumberLit "int" "1")]
        [MstgRep "int"] Nothing)
     (Just [MstgRep "int"]) Nothing)
mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule unitName modName "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False (binds ++ [entryBind])]
run :: [MstgBind] -> Either String ProductionLink
run binds = lowerProductionProgram [mkMod binds] entryName
bindingsOf :: Either String ProductionLink -> Either String [LM.Binding]
bindingsOf (Left why) = Left why
bindingsOf (Right link) = do
  manifests <- mapM (LM.decodeManifest . snd) (plManifests link)
  Right (concatMap LM.manifestBindings manifests)
rowOf :: String -> Either String [LM.Binding] -> Maybe LM.Binding
rowOf _ (Left _) = Nothing
rowOf n (Right rows) = case filter ((== n) . LM.identName . LM.bindingId) rows of
  (r : _) -> Just r
  [] -> Nothing
absentRow :: String -> Either String [LM.Binding] -> Bool
absentRow n rows = case rowOf n rows of
  Just r -> LM.bindingKind r == LM.KindFunction
    && LM.bindingArity r == Just 2
    && LM.bindingArgReps r == Just ["lifted", "int"]
    && LM.bindingResultReps r == Nothing
  Nothing -> False
capturedRows :: Either String [LM.Binding]
capturedRows = bindingsOf (run [fwd "w" locals])
satOnlyRows :: Either String [LM.Binding]
satOnlyRows = bindingsOf (run [fwd "w"
  (MLet False [MstgBind (bnd satId "lifted")
        (MClosure "reentrant" "current" [kId] [bnd snId "lifted"]
           (MApp kId [MVarArg snId]) Nothing Nothing)] fx)])
explicitRows :: Either String [LM.Binding]
explicitRows = bindingsOf (run
  [ MstgBind (MstgBinder (top "e") [] Nothing)
      (MClosure "reentrant" "current" [] args fx (Just [MstgRep "int"]) Nothing) ])
uninf :: [MstgBind] -> Bool
uninf binds = case run binds of
  Left why -> "uninferrable result reps" `isInfixOf` why
  Right _ -> False
checks :: [(String, Bool)]
checks =
  [ ("R-sat-captured-forward", absentRow "w" satOnlyRows)
  , ("R-fail1-j-captured-forward", absentRow "w" capturedRows)
  , ("+concrete-result-kept",
      case rowOf "e" explicitRows of
        Just r -> LM.bindingResultReps r == Just ["int"]
        Nothing -> False)
  , ("-arm-shadowed-formal", uninf [fwd "v" armShadow])
  , ("-let-shadowed-formal", uninf [fwd "u" letShadow])
  , ("-unknown-global", uninf [fwd "g" (MApp ghostId [MVarArg xId])])
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionCapturedForwardCheck ok=" ++ show (length checks))
