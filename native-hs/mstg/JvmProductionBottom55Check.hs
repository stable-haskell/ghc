-- SPDX-License-Identifier: Apache-2.0
-- | Guarded word-returning entries for local and imported bottom CAFs.
-- A linked sibling proves its final call against its own import table.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified LinkMetadata as LM
import MstgAst
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower (lowerProductionArchiveWith)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

u, lib, mainMod :: String
u = "tu55"; lib = "Bottom55Lib"; mainMod = "Bottom55Main"
top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
va :: MstgIdent -> MstgArg
va = MVarArg
msgId, badId, bad2Id, overflowId, valueCon :: MstgIdent
msgId = top lib "v" "lvlMsg"; badId = top lib "v" "bad"
bad2Id = top lib "v" "bad2"; overflowId = top lib "v" "overflowFn"
valueCon = top lib "d" "Msg"
msgF :: MstgIdent
msgF = loc "msg" 0
throwId :: MstgIdent
throwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Exception")
  "v" "throw3" Nothing Nothing
throwIdent :: LM.Identity
throwIdent = LM.Identity { LM.identEntity = "binding", LM.identUnit = "ghc-internal"
  , LM.identModule = "GHC.Internal.Exception", LM.identName = "throw3"
  , LM.identNs = "v", LM.identOrd = Nothing, LM.identParent = Nothing }
errManifest :: Maybe [String] -> LM.Manifest
errManifest res = LM.Manifest
  { LM.manifestUnit = "ghc-internal"
  , LM.manifestModule = "GHC.Internal.Exception"
  , LM.manifestClass = "hs/ghc-internal/GHC/Internal/Exception"
  , LM.manifestBindings = [LM.Binding
      { LM.bindingId = throwIdent, LM.bindingRefs = []
      , LM.bindingKind = LM.KindFunction, LM.bindingLabel = Just 0
      , LM.bindingArity = Just 3
      , LM.bindingArgReps = Just ["lifted", "lifted", "lifted"]
      , LM.bindingResultReps = res, LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing }]
  , LM.manifestImports = [], LM.manifestStatics = [], LM.manifestConstructors = [], LM.manifestStaticDefs = [] }
throwApp :: MstgExpr
throwApp = MApp throwId [va msgF, va msgF, va msgF]
overflowBind :: Bool -> MstgBind
overflowBind badArm = MstgBind (binder overflowId ["lifted"])
  (MClosure "reentrant" "dont-care" []
    [binder msgF ["lifted"]] body
    (Just [MstgRep "lifted"]) (Just True))
  where
    arm = if badArm then MVar msgF else throwApp
    body = MCase (MVar msgF) (binder (loc "ds" 9) ["lifted"]) MPolyAlt
      [ MstgAlt MDefaultAlt [] throwApp
      , MstgAlt (MDataAlt valueCon) [binder (loc "v" 10) ["int"]] arm ]
cafBind :: MstgIdent -> MstgExpr -> MstgBind
cafBind i body = MstgBind (binder i ["lifted"])
  (MClosure "updatable" "caf" [] [] body (Just [MstgRep "lifted"]) Nothing)
mkMod :: String -> [MstgExternal] -> [MstgItem] -> MstgModule
mkMod m exts items = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = exts
  , mstgItems = items }
libMod :: Maybe Bool -> Integer -> Bool -> MstgModule
libMod dead extArity badArm =
  (mkMod lib [MstgExternal throwId extArity "function" "other"
      (Just [MstgRep "lifted"]) dead]
    [ MBindGroup False
        [ MstgBind (binder msgId ["lifted"])
            (MConRhs "singleton" valueCon [MLitArg (NumberLit "int" "7")] Nothing)
        , overflowBind badArm
        , cafBind badId (MApp overflowId [va msgId])
        , cafBind bad2Id (MApp throwId [va msgId, va msgId, va msgId]) ] ])
    { mstgDataCons = [MstgDataCon valueCon (top lib "t" "Msg") 1 1
        (FieldReps [MstgRep "int"])] }
producer :: Maybe [String] -> Maybe Bool -> Integer -> Bool -> Either String [LM.Manifest]
producer res dead extArity badArm = do
  (_, jar) <- lowerProductionArchiveWith [errManifest res] [libMod dead extArity badArm]
  readProductionBootIndex jar
rowKind :: Either String [LM.Manifest] -> String -> Either String LM.BindingKind
rowKind (Right mans) name = case [LM.bindingKind b | mf <- mans
  , b <- LM.manifestBindings mf, LM.identName (LM.bindingId b) == name] of
  (k : _) -> Right k
  [] -> Left "producer row missing"
rowKind (Left why) _ = Left why
notBottom :: Either String [LM.Manifest] -> String -> Bool
notBottom res name = case rowKind res name of
  Right LM.KindBottomCaf -> False
  _ -> True
consumerMod :: MstgModule
consumerMod = mkMod mainMod
    [MstgExternal badId 0 "thunk" "other" (Just [MstgRep "lifted"]) Nothing]
    [MBindGroup False [MstgBind (binder (top mainMod "v" "useIt") ["lifted"])
      (MClosure "reentrant" "" [] [binder (loc "x" 0) ["int"]] (MVar badId)
        (Just [MstgRep "word"]) Nothing)]]
runConsumer :: [LM.Manifest] -> Either String String
runConsumer mans = case lowerProductionArchiveWith mans [consumerMod] of
  Left why -> Left why
  Right (classes, _) -> Right (concatMap (map (toEnum . fromEnum) . BS.unpack . snd) classes)
has :: String -> Either String String -> Bool
has needle (Right b) = needle `isInfixOf` b; has _ _ = False
checks :: [(String, Bool)]; checks =
  let omitted = producer Nothing (Just True) 3 False
      agreed = producer (Just ["lifted"]) (Just True) 3 False
      noDead = producer Nothing Nothing 3 False
      badArm = producer Nothing (Just True) 3 True
      conflict = producer (Just ["int"]) (Just True) 3 False
      wrongArity = producer Nothing (Just True) 2 False
      consumed = omitted >>= runConsumer
      linked dead arm = lowerProductionArchiveWith [errManifest (Just ["lifted"])]
        [libMod dead 3 arm, consumerMod]
      refuses = either (isInfixOf "static slot in word position") (const False)
  in [ ("R+case-caf-stamps-bottom", rowKind omitted "bad" == Right LM.KindBottomCaf)
     , ("R+direct-imported-caf-stamps-bottom", rowKind omitted "bad2" == Right LM.KindBottomCaf)
     , ("+agreed-reps-stamps-bottom", rowKind agreed "bad" == Right LM.KindBottomCaf)
     , ("R+consumer-word-entered-guarded",
        has "enterForCaseReturn" consumed && has "dead-end CAF returned unexpectedly" consumed)
     , ("R-linked-sibling-uses-own-imports", either (const False) (const True) (linked (Just True) False))
     , ("-linked-absent-dead-end", refuses (linked Nothing False))
     , ("-linked-normal-return", refuses (linked (Just True) True))
     , ("-absent-dead-end-external", notBottom noDead "bad")
     , ("-non-bottom-case-arm", notBottom badArm "bad")
     , ("-conflicting-archive-reps", notBottom conflict "bad")
     , ("-wrong-arity-external", notBottom wrongArity "bad")
     ]
main :: IO ()
main = do
  case lowerProductionArchiveWith [errManifest (Just ["lifted"])] [libMod Nothing 3 False, consumerMod] of
    Left why | not ("static slot in word position" `isInfixOf` why) -> hPutStrLn stderr why
    _ -> pure ()
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionBottom55Check ok=" ++ show (length checks))
