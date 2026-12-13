-- SPDX-License-Identifier: Apache-2.0
-- | Behavioral triad for the archive forwarder proof stamp
-- ('LM.KindForwardFunction', wire @kind:function@ plus
-- @forwarded:true@), through the public production APIs only:
-- (R) the tcrun044\/T19288 shape -- a concrete @[lifted]@ caller
-- tail-calling a saturated cross-module forwarder previously
-- refused "result shape mismatch in tail call" against the
-- archive's absent result reps. After the fix the producer stamps
-- the structurally proven forwarder, the consumer indexes the
-- canonical marked key and admits the exact saturated import.
-- (+) word-lane forwarding (@[int]@ caller to a forwarder whose
-- lifted formal is instantiated by an int leaf) also crosses a
-- producer->archive->consumer boundary, and standalone
-- 'lowerProductionProgram' emission keeps 'LM.KindFunction' for
-- the same bind. (-) a hand-demoted row (stamp missing) refuses
-- the saturated call, and hand-spoofed stamps (result reps
-- present; negative label) refuse fail-closed at
-- archive indexing.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionProof122Check.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower
  (ProductionLink (..), lowerProductionArchiveWith, lowerProductionProgram)
import qualified LinkMetadata as LM
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, libMod, mainMod :: String
unitName = "u122"; libMod = "Proof122Lib"; mainMod = "Proof122Main"
entryName :: String
entryName = mainMod ++ ".entry"
topFor :: String -> String -> MstgIdent
topFor m n = MstgIdent (Just unitName) (Just m) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
kId, sId, xId :: MstgIdent
kId = loc "k" 1; sId = loc "s" 2; xId = loc "x" 3
binder :: MstgIdent -> String -> MstgBinder
binder i r = MstgBinder i [MstgRep r] Nothing
closureBind :: (String -> MstgIdent) -> String -> [MstgBinder]
            -> MstgExpr -> Maybe [String] -> MstgBind
closureBind topN n binders body reps =
  MstgBind (MstgBinder (topN n) [] Nothing)
    (MClosure "reentrant" "current" [] binders body (map MstgRep <$> reps) Nothing)
var :: MstgIdent -> MstgArg
var = MVarArg
ksArgs, kwArgs :: [MstgBinder]
ksArgs = [binder kId "lifted", binder sId "lifted"]
kwArgs = [binder kId "lifted", binder xId "int"]
fwdR, fwdW, leafR, leafW, midR, midW, midX, entryBind :: MstgBind
fwdR = closureBind (topFor libMod) "fwdr" ksArgs (MApp kId [var sId]) Nothing
fwdW = closureBind (topFor libMod) "fwdw" kwArgs (MApp kId [var xId]) Nothing
leafR = closureBind (topFor mainMod) "leafr" [binder sId "lifted"] (MVar sId) (Just ["lifted"])
leafW = closureBind (topFor mainMod) "leafw" [binder xId "int"] (MVar xId) (Just ["int"])
midR = closureBind (topFor mainMod) "midr" [binder sId "lifted"]
  (MApp (topFor libMod "fwdr") [var (topFor mainMod "leafr"), var sId]) (Just ["lifted"])
midW = closureBind (topFor mainMod) "midw" [binder xId "int"]
  (MApp (topFor libMod "fwdw") [var (topFor mainMod "leafw"), var xId]) (Just ["int"])
midX = closureBind (topFor mainMod) "midx" [binder sId "lifted"]
  (MApp (topFor libMod "fwdr") [var (topFor mainMod "leafr"), var sId]) (Just ["lifted"])
entryBind = MstgBind (MstgBinder (topFor mainMod "entry") [] Nothing)
  (MClosure "reentrant" "current" [] [binder xId "int"]
     (MOp (MPrimOp "+#") [var xId, MLitArg (NumberLit "int" "1")]
        [MstgRep "int"] Nothing)
     (Just [MstgRep "int"]) Nothing)
mkMod :: String -> [MstgBind] -> MstgModule
mkMod m binds = MstgModule unitName m "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False binds]
libModule :: MstgModule
libModule = mkMod libMod [fwdR, fwdW]
producerMans :: Either String [LM.Manifest]
producerMans = do
  (_, jar) <- lowerProductionArchiveWith [] [libModule]
  readProductionBootIndex jar
rowKind :: Either String [LM.Manifest] -> String -> Either String LM.BindingKind
rowKind (Right mans) name = case [LM.bindingKind b | mf <- mans
  , b <- LM.manifestBindings mf, LM.identName (LM.bindingId b) == name] of
  (k : _) -> Right k
  [] -> Left "producer row missing"
rowKind (Left why) _ = Left why
mapRow :: String -> (LM.Binding -> LM.Binding) -> [LM.Manifest] -> [LM.Manifest]
mapRow name f = map (\mf -> mf { LM.manifestBindings =
  [if LM.identName (LM.bindingId b) == name then f b else b
   | b <- LM.manifestBindings mf] })
consume :: [LM.Manifest] -> [MstgBind] -> Either String String
consume mans binds = case lowerProductionArchiveWith mans [mkMod mainMod binds] of
  Left why -> Left why
  Right _ -> Right "ok"
isRightE :: Either String a -> Bool
isRightE (Right _) = True
isRightE (Left _) = False
refuses :: String -> Either String String -> Bool
refuses needle (Left why) = needle `isInfixOf` why
refuses _ (Right _) = False
standaloneKind :: Either String LM.BindingKind
standaloneKind = case lowerProductionProgram
    [libModule, mkMod mainMod [leafR, midX, entryBind]] entryName of
  Left why -> Left why
  Right link -> do
    mans <- mapM (LM.decodeManifest . snd) (plManifests link)
    rowKind (Right mans) "fwdr"
progR, progW :: Either String String
progR = producerMans >>= (\mans -> consume mans [leafR, midR])
progW = producerMans >>= (\mans -> consume mans [leafW, midW])
missingStamp, spoofReps, spoofLabel :: Either String String
missingStamp = producerMans >>= (\mans -> consume
  (mapRow "fwdr" (\b -> b { LM.bindingKind = LM.KindFunction }) mans) [leafR, midR])
spoofReps = producerMans >>= (\mans -> consume
  (mapRow "fwdr" (\b -> b { LM.bindingResultReps = Just ["lifted"] }) mans) [leafR, midR])
spoofLabel = producerMans >>= (\mans -> consume
  (mapRow "fwdr" (\b -> b { LM.bindingLabel = Just (-1) }) mans) [leafR, midR])
checks :: [(String, Bool)]
checks =
  [ ("R+tcrun044-T19288-archive-forward-ref", isRightE progR)
  , ("+producer-stamps-forward-function"
    , rowKind producerMans "fwdr" == Right LM.KindForwardFunction
      && rowKind producerMans "fwdw" == Right LM.KindForwardFunction)
  , ("+archive-forward-word", isRightE progW)
  , ("+standalone-program-keeps-kind-function"
    , standaloneKind == Right LM.KindFunction)
  , ("-hand-missing-stamp-refuses"
    , refuses "result shape mismatch in tail call" missingStamp)
  , ("-spoof-result-reps-refuses"
    , refuses "malformed forward function binding" spoofReps)
  , ("-spoof-negative-label-refuses"
    , refuses "malformed forward function binding" spoofLabel)
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  mapM_ (\(n, ok) -> if ok then putStrLn ("PASS " ++ n) else pure ()) checks
  unless (null failures) exitFailure
  putStrLn ("JvmProductionProof122Check ok=" ++ show (length checks))
