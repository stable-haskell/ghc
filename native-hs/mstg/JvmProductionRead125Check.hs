-- SPDX-License-Identifier: Apache-2.0
-- | Behavioral triad for class-bound forwarding evidence through
-- the public production APIs only: the real emitted library
-- (forwarded + ordinary bindings) is archived via the real
-- 'JarWriter', indexed by 'readProductionBootIndex', and tampered
-- manifests are re-archived the same way. (R) an ordinary function
-- relabelled as forwarded with its result reps removed was
-- accepted before this gate (the index never compared the class
-- attribute); now the paired-manifest evidence differs from the
-- class payload and refuses. (+) valid forwarded and legacy
-- both-absent archives index. (-) marker stripped, a stale
-- forged label, missing/forged payloads and a truncated class
-- all refuse. Standalone: ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionRead125Check.hs
-- (not run this wave).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JarWriter (writeJar)
import JvmEmitVerify (checkClassForwardingEvidence)
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower (lowerProductionArchiveWith)
import qualified LinkMetadata as LM
import PkgCasFormat (utf8Encode)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, libMod :: String
unitName = "u125"; libMod = "Read125Lib"
topFor :: String -> MstgIdent
topFor n = MstgIdent (Just unitName) (Just libMod) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
kId, sId :: MstgIdent
kId = loc "k" 1; sId = loc "s" 2
binder :: MstgIdent -> String -> MstgBinder
binder i r = MstgBinder i [MstgRep r] Nothing
closureBind :: String -> [MstgBinder] -> MstgExpr -> Maybe [String] -> MstgBind
closureBind n binders body reps =
  MstgBind (MstgBinder (topFor n) [] Nothing)
    (MClosure "reentrant" "current" [] binders body (map MstgRep <$> reps) Nothing)
fwdR, plainR :: MstgBind
fwdR = closureBind "fwdr" [binder kId "lifted", binder sId "lifted"]
  (MApp kId [MVarArg sId]) Nothing
plainR = closureBind "plainr" [binder sId "lifted"] (MVar sId) (Just ["lifted"])
mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule unitName libMod "jvm25" "3.0" [] [] [] [] [] [MBindGroup False binds]
producer, legacyProd :: Either String ([(String, BS.ByteString)], BS.ByteString)
producer = lowerProductionArchiveWith [] [mkMod [fwdR, plainR]]
legacyProd = lowerProductionArchiveWith [] [mkMod [plainR]]
singleManifest :: Either String [LM.Manifest] -> Either String LM.Manifest
singleManifest (Right [m]) = Right m
singleManifest (Right _) = Left "expected one manifest"
singleManifest (Left why) = Left why
libManifest :: Either String LM.Manifest
libManifest = singleManifest (producer >>= \(_, jar) -> readProductionBootIndex jar)
classBytesOf :: Either String ([(String, BS.ByteString)], BS.ByteString) -> Either String BS.ByteString
classBytesOf rows = do
  (classes, _) <- rows
  m <- libManifest
  case lookup (LM.manifestClass m) classes of
    Just bytes -> Right bytes
    Nothing -> Left "emitted class missing"
legacyClass :: Either String BS.ByteString
legacyClass = do
  (classes, jar) <- legacyProd
  mans <- readProductionBootIndex jar
  m <- singleManifest (Right mans)
  case lookup (LM.manifestClass m) classes of
    Just bytes -> Right bytes
    Nothing -> Left "legacy class missing"
mapRow :: String -> (LM.Binding -> LM.Binding) -> LM.Manifest -> LM.Manifest
mapRow name f m = m { LM.manifestBindings =
  [if LM.identName (LM.bindingId b) == name then f b else b | b <- LM.manifestBindings m] }
ensureForward :: LM.Binding -> LM.Binding
ensureForward b = b { LM.bindingKind = LM.KindForwardFunction
  , LM.bindingResultReps = Nothing
  , LM.bindingLabel = Just (maybe 0 id (LM.bindingLabel b))
  , LM.bindingArity = Just (maybe 1 id (LM.bindingArity b))
  , LM.bindingArgReps = Just (maybe ["lifted"] id (LM.bindingArgReps b)) }
repack :: (LM.Manifest -> LM.Manifest) -> Either String String
repack tamper = do
  (classes, _) <- producer
  m <- fmap tamper libManifest
  bytes <- case lookup (LM.manifestClass m) classes of
    Just b -> Right b
    Nothing -> Left "emitted class missing"
  let owner = LM.manifestClass m
  jar <- writeJar Nothing [ (owner ++ ".class", bytes)
                          , (owner ++ ".link.json", utf8Encode (LM.encodeManifest m)) ]
  _ <- readProductionBootIndex jar
  Right "ok"
isRightE :: Either String a -> Bool
isRightE (Right _) = True
isRightE (Left _) = False
refuses :: String -> Either String a -> Bool
refuses needle (Left why) = needle `isInfixOf` why
refuses _ (Right _) = False
validFwd, validLegacy :: Either String String
validFwd = repack id
validLegacy = do
  (_, jar) <- legacyProd
  _ <- readProductionBootIndex jar
  Right "ok"
owner125 :: String
owner125 = case libManifest of
  Right m -> LM.manifestClass m
  Left _ -> "hs/u125/Read125Lib"
forgedPayload :: Maybe BS.ByteString
forgedPayload = Just (utf8Encode "forged-forwarding-evidence")
checks :: [(String, Bool)]
checks =
  [ ("R-forged-relabel-ordinary-refuses"
    , refuses "GhcForwarders" (repack (mapRow "plainr" ensureForward)))
  , ("+valid-forwarded-archive-accepted", isRightE validFwd)
  , ("+legacy-both-absent-accepted", isRightE validLegacy)
  , ("-marker-stripped-extra-attr-refuses"
    , refuses "GhcForwarders" (repack (mapRow "fwdr" (\b -> b { LM.bindingKind = LM.KindFunction }))))
  , ("-stale-forged-label-refuses"
    , refuses "GhcForwarders" (repack (mapRow "fwdr" (\b -> b { LM.bindingLabel = Just (maybe 0 (+ 1) (LM.bindingLabel b)) }))))
  , ("-missing-attr-refuses"
    , refuses "missing required GhcForwarders" (legacyClass >>= \b -> checkClassForwardingEvidence owner125 b forgedPayload))
  , ("-forged-payload-refuses"
    , refuses "does not match paired manifest" (classBytesOf producer >>= \b -> checkClassForwardingEvidence owner125 b forgedPayload))
  , ("-truncated-class-refuses"
    , refuses "not structurally complete" (classBytesOf producer >>= \b -> checkClassForwardingEvidence owner125 (BS.take 24 b) forgedPayload))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  mapM_ (\(n, ok) -> if ok then putStrLn ("PASS " ++ n) else pure ()) checks
  unless (null failures) exitFailure
  putStrLn ("JvmProductionRead125Check ok=" ++ show (length checks))
