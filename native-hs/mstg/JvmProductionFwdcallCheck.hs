-- SPDX-License-Identifier: Apache-2.0
-- | Behavioral triad for strict saturated return forwarding in
-- 'JvmProductionLower.lowerCallTail' (slot fwdcall), through the
-- public 'lowerProductionProgram' only:
-- (R) the pinned chain shape @mid(s) = fwd(leaf,s)@ with
-- @fwd(k,s) = k s@ and absent @type_reps@ (ResForward) previously
-- refused "result shape mismatch in tail call" against the
-- caller's concrete @[lifted]@. (+) after the fix the saturated
-- call is accepted, @fwd@ keeps absent result reps in its
-- manifest row (@bindingResultReps = Nothing@), and a
-- forwarder-to-forwarder link (transparent caller) still
-- lowers by the exact-shape rule. (+) the same forwarding with
-- the caller's concrete word lane (@[int]@ mid calling a
-- forwarder whose lifted formal is instantiated by an
-- int-returning leaf: a lifted formal does not imply a lifted
-- result) is accepted, and cross-module the import resolves to
-- the exact linked @mcOthers@ binding. (-) a known lane
-- mismatch (concrete @[lifted]@ caller to a concrete @[int]@
-- callee) still refuses "result shape mismatch in tail call",
-- and an unknown unlinked external refuses fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionFwdcallCheck.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (ProductionLink (..), lowerProductionProgram)
import qualified LinkMetadata as LM
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, mainMod, libMod :: String
unitName = "main"; mainMod = "FwdcallMain"; libMod = "FwdcallLib"
entryName :: String
entryName = mainMod ++ ".entry"
topFor :: String -> String -> MstgIdent
topFor m n = MstgIdent (Just unitName) (Just m) "v" n Nothing Nothing
top :: String -> MstgIdent
top = topFor mainMod
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
kId, sId, xId :: MstgIdent
kId = loc "k" 1; sId = loc "s" 2; xId = loc "x" 3
ghostId :: MstgIdent
ghostId = MstgIdent (Just "ghost-unit") (Just "Ghost") "v" "g" Nothing Nothing
binder :: MstgIdent -> String -> MstgBinder
binder i r = MstgBinder i [MstgRep r] Nothing
closureBind :: (String -> MstgIdent) -> String -> [MstgBinder]
            -> MstgExpr -> Maybe [String] -> MstgBind
closureBind topN n binders body reps =
  MstgBind (MstgBinder (topN n) [] Nothing)
    (MClosure "reentrant" "current" [] binders body (map MstgRep <$> reps) Nothing)
ksArgs :: [MstgBinder]
ksArgs = [binder kId "lifted", binder sId "lifted"]
kwArgs :: [MstgBinder]
kwArgs = [binder kId "lifted", binder xId "int"]
appTo :: MstgIdent -> [MstgArg] -> MstgExpr
appTo = MApp
var :: MstgIdent -> MstgArg
var = MVarArg
fwdR, fwdR2, leafR, midR, fwdW, leafW, midW, badR, badExt :: MstgBind
fwdR = closureBind top "fwdr" ksArgs (appTo kId [var sId]) Nothing
fwdR2 = closureBind top "fwdr2" ksArgs (appTo (top "fwdr") [var kId, var sId]) Nothing
leafR = closureBind top "leafr" [binder sId "lifted"] (MVar sId) (Just ["lifted"])
midR = closureBind top "midr" [binder sId "lifted"]
  (appTo (top "fwdr") [var (top "leafr"), var sId]) (Just ["lifted"])
fwdW = closureBind top "fwdw" kwArgs (appTo kId [var xId]) Nothing
leafW = closureBind top "leafw" [binder xId "int"] (MVar xId) (Just ["int"])
midW = closureBind top "midw" [binder xId "int"]
  (appTo (top "fwdw") [var (top "leafw"), var xId]) (Just ["int"])
badR = closureBind top "badr" [binder xId "int"]
  (appTo (top "leafw") [var xId]) (Just ["lifted"])
badExt = closureBind top "badext" [binder xId "int"]
  (appTo ghostId [var xId]) (Just ["int"])
fwdX :: MstgBind
fwdX = closureBind (topFor libMod) "fwdx" ksArgs (appTo kId [var sId]) Nothing
midX :: MstgBind
midX = closureBind top "midx" [binder sId "lifted"]
  (appTo (topFor libMod "fwdx") [var (top "leafr"), var sId]) (Just ["lifted"])
entryBind :: MstgBind
entryBind = MstgBind (MstgBinder (top "entry") [] Nothing)
  (MClosure "reentrant" "current" [] [binder xId "int"]
     (MOp (MPrimOp "+#") [var xId, MLitArg (NumberLit "int" "1")]
        [MstgRep "int"] Nothing)
     (Just [MstgRep "int"]) Nothing)
mkMod :: String -> [MstgBind] -> MstgModule
mkMod m binds = MstgModule unitName m "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False binds]
runMods :: [MstgModule] -> Either String ProductionLink
runMods = (`lowerProductionProgram` entryName)
rowsOf :: Either String ProductionLink -> Either String [LM.Binding]
rowsOf (Left why) = Left why
rowsOf (Right link) = do
  manifests <- mapM (LM.decodeManifest . snd) (plManifests link)
  Right (concatMap LM.manifestBindings manifests)
rowOf :: String -> Either String [LM.Binding] -> Maybe LM.Binding
rowOf _ (Left _) = Nothing
rowOf n (Right rows) = case filter ((== n) . LM.identName . LM.bindingId) rows of
  (r : _) -> Just r
  [] -> Nothing
absentRow :: String -> [String] -> Either String [LM.Binding] -> Bool
absentRow n argReps rows = case rowOf n rows of
  Just r -> LM.bindingKind r == LM.KindFunction
    && LM.bindingResultReps r == Nothing
    && LM.bindingArgReps r == Just argReps
  Nothing -> False
isRightE :: Either String a -> Bool
isRightE (Right _) = True
isRightE (Left _) = False
refuses :: String -> Either String ProductionLink -> Bool
refuses needle (Left why) = needle `isInfixOf` why
refuses _ (Right _) = False
progLifted, progWord, progX, progBad, progGhost :: Either String ProductionLink
progLifted = runMods [mkMod mainMod [fwdR, fwdR2, leafR, midR, entryBind]]
progWord = runMods [mkMod mainMod [fwdW, leafW, midW, entryBind]]
progX = runMods [mkMod libMod [fwdX], mkMod mainMod [leafR, midX, entryBind]]
progBad = runMods [mkMod mainMod [leafW, badR, entryBind]]
progGhost = runMods [mkMod mainMod [badExt, entryBind]]
checks :: [(String, Bool)]
checks =
  [ ("R+pinned-chain-lifted-accepted", isRightE progLifted)
  , ("+transparent-result-preserved", absentRow "fwdr" ["lifted", "lifted"] (rowsOf progLifted)
      && absentRow "fwdr2" ["lifted", "lifted"] (rowsOf progLifted))
  , ("+caller-word-lane-accepted", isRightE progWord
      && absentRow "fwdw" ["lifted", "int"] (rowsOf progWord))
  , ("+cross-module-linked-forward", isRightE progX
      && absentRow "fwdx" ["lifted", "lifted"] (rowsOf progX))
  , ("-known-lane-mismatch", refuses "result shape mismatch in tail call" progBad)
  , ("-unknown-external", refuses "unknown import" progGhost
      || refuses "result shape mismatch in tail call" progGhost)
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionFwdcallCheck ok=" ++ show (length checks))
