-- SPDX-License-Identifier: Apache-2.0
-- | Triad for marked-bottom CAFs beyond the lowering (cafcompat51):
-- a 'LM.KindBottomCaf' manifest row is an ordinary CAF entry on the
-- wire (kind @caf@ plus @dead_end:true@), so the production
-- executable root check and the envelope companion must neither
-- reject it nor loosen any other row shape.
--
-- Regression: marked-bottom root/envelope rows were refused.
-- Positive: ordinary and marked-bottom CAF forms pass both paths.
-- Negative: marked-bottom with arity, no label, under a function
-- capture, or against a 'Function' method all still refuse.
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.ByteString as BS
import EnvelopePackager (PackagedEnvelope (..), packageEnvelope)
import FinishedMethod (FinishedMethod (..), FinishedOp (..), InfoKind (..),
                       MethodInfo (..))
import JarWriter (ZipEntryRaw (..), decodeNameBytes, readZipEntriesRaw, writeJar)
import qualified LinkMetadata as LM
import JvmProductionExecutable (productionEntryRows)
import JvmProductionLower (lowerProductionArchiveWith)
import MstgAst
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

bytesOf :: String -> BS.ByteString
bytesOf = BS.pack . map (fromIntegral . ord)
top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just "main") (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
rootBind, rootCafBind, cafBind :: MstgBind
rootBind = MstgBind (binder (top ":Main" "v" "main") ["lifted"])
  (MClosure "reentrant" "" [] [binder (loc "s" 0) ["void"]]
    (MVar (top "Main" "v" "val")) (Just [MstgRep "lifted"]) Nothing)
rootCafBind = MstgBind (binder (top ":Main" "v" "main") ["lifted"])
  (MClosure "updatable" "caf" [] [] (MVar (top "Main" "v" "val"))
    (Just [MstgRep "lifted"]) Nothing)
cafBind = MstgBind (binder (top "Main" "v" "val") ["lifted"])
  (MClosure "updatable" "caf" [] [] (MCon (top "Main" "d" "MkT")
    [MLitArg (NumberLit "word" "7")]) (Just [MstgRep "lifted"]) Nothing)
modWith :: [MstgBind] -> MstgModule
modWith binds = MstgModule
  { mstgUnit = "main", mstgName = "Main", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top "Main" "d" "MkT") (top "Main" "t" "T") 1 1
      (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False binds] }
archiveOf :: [MstgModule] -> BS.ByteString
archiveOf mods = case lowerProductionArchiveWith [] mods of
  Right (_, jar) -> jar; Left _ -> BS.empty
rowsOf :: BS.ByteString -> [(String, BS.ByteString)]
rowsOf jar = case readZipEntriesRaw jar of
  Right es -> [(zerPath e, zerPayload e) | e <- es]; Left _ -> []
jarOf :: [(String, BS.ByteString)] -> BS.ByteString
jarOf rows = case writeJar Nothing rows of Right b -> b; Left _ -> BS.empty
rootIdentity :: LM.Identity
rootIdentity = LM.Identity "binding" "main" ":Main" "main" "v" Nothing Nothing
mapRoot :: (LM.Binding -> LM.Binding) -> BS.ByteString -> BS.ByteString
mapRoot f jar = jarOf (mapManifest (rowsOf jar))
  where
    mapManifest rows =
      [(p, if p == "hs/main/Main.link.json" then maybe b id (enc b) else b)
       | (p, b) <- rows]
    enc b = case decodeNameBytes b >>= LM.decodeManifest of
      Right m -> Just (bytesOf (LM.encodeManifest (upd m))); Left _ -> Nothing
    upd m = m { LM.manifestBindings = map (isRoot f) (LM.manifestBindings m) }
    isRoot g b = if LM.bindingId b == rootIdentity then g b else b
rootMods, cafMods :: [MstgModule]
rootMods = [modWith [rootBind, cafBind]]
cafMods = [modWith [rootCafBind, cafBind]]
rootJar, cafJar :: BS.ByteString
rootJar = archiveOf rootMods
cafJar = archiveOf cafMods
asBottom :: LM.Binding -> LM.Binding
asBottom b = b { LM.bindingKind = LM.KindBottomCaf, LM.bindingArity = Nothing
               , LM.bindingArgReps = Nothing, LM.bindingResultReps = Nothing }
bottomCafJar, bottomArityJar, bottomUnderFunctionJar :: BS.ByteString
bottomCafJar = mapRoot asBottom cafJar
bottomArityJar = mapRoot (\b -> (asBottom b) { LM.bindingArity = Just 0 }) cafJar
bottomUnderFunctionJar = mapRoot asBottom rootJar

entryId, stepId :: LM.Identity
entryId = LM.Identity "binding" "main" "PureMain" "entry" "v" Nothing Nothing
stepId = LM.Identity "binding" "main" "PureHelper" "step" "v" Nothing Nothing
thunkMethod :: FinishedMethod
thunkMethod = FinishedMethod
  { fmBinding = entryId, fmOwner = "hs/main/PureMain", fmName = "b0"
  , fmDescriptor = "(Lghcjvm/rts/Fiber;)I"
  , fmDocHash = replicate 64 'c', fmSrcHash = replicate 64 'd'
  , fmMaxLocals = 2
  , fmInfos = [MethodInfo 0 Thunk "entry" 0 0 0 0 0 False]
  , fmCode = [FLoadRef 1, FPop, FLdcInt 2, FIReturn] }
envWith :: LM.Binding -> FinishedMethod -> PackagedEnvelope
envWith row method = PackagedEnvelope
  { peUnit = "main", peModule = "PureMain", peOwner = "hs/main/PureMain"
  , peDocHash = replicate 64 'c', peSrcHash = replicate 64 'd'
  , peMethods = [method], peImports = [stepId], peStatics = [entryId]
  , peDataBindings = [], peBindings = [row]
  , peImportRows = [LM.Import stepId 1 ["int"] (Just ["int"])]
  , peStaticRows = [LM.StaticEntry entryId "binding"]
  , peCtors = [], peStaticDefs = [], peBodyLiterals = [], peNonPublicLabels = []
  , peEntry = Just ("PureMain", entryId, 0) }
cafRow, bottomRow :: LM.Binding
cafRow = LM.Binding entryId [stepId] LM.KindCaf
  (Just 0) Nothing Nothing Nothing Nothing Nothing
bottomRow = cafRow { LM.bindingKind = LM.KindBottomCaf }
funcMethod :: FinishedMethod
funcMethod = thunkMethod
  { fmInfos = [MethodInfo 0 Function "entry" 0 0 0 0 0 False] }

type Check = (String, Bool, String)
okCase :: String -> Either String a -> Check
okCase n (Right _) = (n, True, "")
okCase n (Left e) = (n, False, "unexpectedly refused: " ++ e)
leftCase :: String -> Either String a -> Check
leftCase n (Left e) = (n, True, e)
leftCase n (Right _) = (n, False, "unexpectedly accepted")
checks :: [Check]
checks =
  [ okCase "+caf-root" (productionEntryRows cafMods "Main" cafJar)
  , okCase "regression+bottom-caf-root"
      (productionEntryRows cafMods "Main" bottomCafJar)
  , okCase "+caf-envelope" (packageEnvelope (envWith cafRow thunkMethod))
  , okCase "regression+bottom-caf-envelope"
      (packageEnvelope (envWith bottomRow thunkMethod))
  , leftCase "-bottom-root-arity"
      (productionEntryRows cafMods "Main" bottomArityJar)
  , leftCase "-bottom-root-under-function-capture"
      (productionEntryRows rootMods "Main" bottomUnderFunctionJar)
  , leftCase "-bottom-envelope-arity" (packageEnvelope
      (envWith (bottomRow { LM.bindingArity = Just 0 }) thunkMethod))
  , leftCase "-bottom-envelope-no-label" (packageEnvelope
      (envWith (bottomRow { LM.bindingLabel = Nothing }) thunkMethod))
  , leftCase "-bottom-envelope-function-method"
      (packageEnvelope (envWith bottomRow funcMethod))
  ]
main :: IO ()
main = do
  mapM_ (\(n, ok, why) -> unless ok (hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ why))) checks
  unless (all (\(_, ok, _) -> ok) checks) exitFailure
  putStrLn ("JvmProductionCafcompat51Check: PASS (" ++ show (length checks) ++ ")")
