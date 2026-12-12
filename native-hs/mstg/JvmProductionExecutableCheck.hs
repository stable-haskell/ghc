-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for JvmProductionExecutable (packroot38): real
-- class/manifest pairs from lowerProductionArchiveWith; the
-- synthetic :Main.main binder is lowered as a real top-level
-- function (logical arity 1, void formal, [lifted] result).
-- (+) the root archive yields its pairs plus one canonical entry
-- row; (-) missing/wrong-module/misshapen/duplicate root, legacy
-- bridge row, unpaired class, pre-existing entry record and a
-- non-main spec symbol all refuse. (R) production archives carry
-- no entry record, so these rows are the previously missing link.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg -inative-hs/codegen
-- JvmProductionExecutableCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isSuffixOf, sortOn)
import qualified Data.ByteString as BS
import ExecutableJarAssembler (ExecutableJarSpec (..))
import JarWriter (ZipEntryRaw (..), decodeNameBytes, readZipEntriesRaw, writeJar)
import qualified LinkMetadata as LM
import JvmProductionExecutable (packageProductionExecutable, productionEntryRows)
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
rootBind, cafBind, plainBind :: MstgBind
rootBind = MstgBind (binder (top ":Main" "v" "main") ["lifted"])
  (MClosure "reentrant" "" [] [binder (loc "s" 0) ["void"]]
    (MVar (top "Main" "v" "val")) (Just [MstgRep "lifted"]) Nothing)
cafBind = MstgBind (binder (top "Main" "v" "val") ["lifted"])
  (MClosure "updatable" "caf" [] [] (MCon (top "Main" "d" "MkT")
    [MLitArg (NumberLit "word" "7")]) (Just [MstgRep "lifted"]) Nothing)
plainBind = MstgBind (binder (top "Main" "v" "f") ["lifted"])
  (MClosure "reentrant" "" [] [binder (loc "x" 1) ["lifted"]]
    (MVar (loc "x" 1)) (Just [MstgRep "lifted"]) Nothing)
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
rootJar, plainJar :: BS.ByteString
rootJar = archiveOf rootMods
rootMods, cafMods :: [MstgModule]
rootMods = [modWith [rootBind, cafBind]]
cafMods = [modWith [MstgBind (binder (top ":Main" "v" "main") ["lifted"])
  (MClosure "updatable" "caf" [] [] (MVar (top "Main" "v" "val"))
    (Just [MstgRep "lifted"]) Nothing), cafBind]]
plainJar = archiveOf [modWith [plainBind, cafBind]]
realClass :: BS.ByteString
realClass = case [b | (p, b) <- rowsOf rootJar, ".class" `isSuffixOf` p] of
  (b : _) -> b; [] -> BS.empty
rootIdentity :: LM.Identity
rootIdentity = LM.Identity "binding" "main" ":Main" "main" "v" Nothing Nothing
mapManifest :: String -> (LM.Manifest -> LM.Manifest)
  -> [(String, BS.ByteString)] -> [(String, BS.ByteString)]
mapManifest path f rows =
  [(p, if p == path then maybe b id (enc b) else b) | (p, b) <- rows]
  where enc b = case decodeNameBytes b >>= LM.decodeManifest of
          Right m -> Just (bytesOf (LM.encodeManifest (f m))); Left _ -> Nothing
mapRoot :: (LM.Binding -> LM.Binding) -> BS.ByteString
mapRoot f = jarOf (mapManifest "hs/main/Main.link.json" upd (rowsOf rootJar))
  where upd m = m { LM.manifestBindings = map (\b ->
          if LM.bindingId b == rootIdentity then f b else b) (LM.manifestBindings m) }
dupRootJar :: BS.ByteString
dupRootJar = jarOf (mapManifest "hs/main/Main.link.json"
  (\m -> m { LM.manifestBindings = LM.manifestBindings m
      ++ [b | b <- LM.manifestBindings m, LM.bindingId b /= rootIdentity] })
  (rowsOf rootJar))
dummySpec :: ExecutableJarSpec
dummySpec = ExecutableJarSpec "/nonexistent/boot.jar" [] "Main" "main"
  "/nonexistent/rts" "/nonexistent/bcprov.jar" Nothing Nothing
expectedEntry :: LM.JVal
expectedEntry = LM.JObj
  [ ("declaring_module", LM.JStr "Main")
  , ("entry", LM.JObj [ ("entity", LM.JStr "binding"), ("module", LM.JStr ":Main")
      , ("name", LM.JStr "main"), ("ns", LM.JStr "v"), ("unit", LM.JStr "main") ])
  , ("io", LM.JBool True), ("schema", LM.JNum 1) ]
type Check = (String, Bool, String)
eqCase :: (Eq a, Show a) => String -> a -> a -> Check
eqCase n e a = (n, a == e, "expected=" ++ show e ++ " actual=" ++ show a)
leftCase :: String -> Either String a -> Check
leftCase n (Left e) = (n, True, e)
leftCase n (Right _) = (n, False, "unexpectedly accepted")
rowsOr :: Either String [(FilePath, BS.ByteString)] -> [(FilePath, BS.ByteString)]
rowsOr (Right r) = r; rowsOr (Left _) = []
goodRows :: [(FilePath, BS.ByteString)]
goodRows = rowsOr (productionEntryRows rootMods "Main" rootJar)
checks :: [Check]
checks =
  [ eqCase "+rows-preserve-user-pairs" (sortOn fst (rowsOf rootJar))
      (sortOn fst [r | r <- goodRows, fst r /= "META-INF/ghcjvm/entry.json"])
  , eqCase "+exactly-one-entry-row" 1
      (length [() | (p, _) <- goodRows, p == "META-INF/ghcjvm/entry.json"])
  , eqCase "+canonical-entry-json" (Right expectedEntry)
      (case [b | (p, b) <- goodRows, p == "META-INF/ghcjvm/entry.json"] of
        [b] -> decodeNameBytes b >>= LM.parseCanonical; _ -> Left "entry row missing")
  , eqCase "regression-O0-root-caf" True
      (not (null (rowsOr (productionEntryRows cafMods "Main" (archiveOf cafMods)))))
  , leftCase "-caf-source-function-manifest" (productionEntryRows cafMods "Main" rootJar)
  , leftCase "-missing-root" (productionEntryRows rootMods "Main" plainJar)
  , leftCase "-wrong-module" (productionEntryRows rootMods "Other" rootJar)
  , leftCase "-empty-module" (productionEntryRows rootMods "" rootJar)
  , leftCase "-arity" (productionEntryRows rootMods "Main"
      (mapRoot (\b -> b { LM.bindingArity = Just 0 })))
  , leftCase "-arg-reps" (productionEntryRows rootMods "Main"
      (mapRoot (\b -> b { LM.bindingArgReps = Just ["lifted"] })))
  , leftCase "-result-reps" (productionEntryRows rootMods "Main"
      (mapRoot (\b -> b { LM.bindingResultReps = Just ["int"] })))
  , leftCase "-kind-caf" (productionEntryRows rootMods "Main"
      (mapRoot (\b -> b { LM.bindingKind = LM.KindCaf, LM.bindingArity = Nothing
                        , LM.bindingArgReps = Nothing, LM.bindingResultReps = Nothing })))
  , leftCase "-duplicate-root" (productionEntryRows rootMods "Main" dupRootJar)
  , leftCase "-legacy-bridge" (productionEntryRows rootMods "Main"
      (jarOf (("bridge/rt/Legacy.class", realClass) : rowsOf rootJar)))
  , leftCase "-unpaired-class" (productionEntryRows rootMods "Main"
      (jarOf [r | r <- rowsOf rootJar, not (".link.json" `isSuffixOf` fst r)]))
  , leftCase "-preexisting-entry" (productionEntryRows rootMods "Main"
      (jarOf (("META-INF/ghcjvm/entry.json", bytesOf "{}") : rowsOf rootJar)))
  ]
main :: IO ()
main = do
  symbol <- leftCase "-spec-symbol"
    <$> packageProductionExecutable dummySpec { ejsEntrySymbol = "rawMain" } rootMods rootJar
  let allChecks = checks ++ [symbol]
  mapM_ (\(n, ok, why) -> unless ok (hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ why))) allChecks
  unless (all (\(_, ok, _) -> ok) allChecks) exitFailure
  putStrLn ("JvmProductionExecutableCheck: PASS (" ++ show (length allChecks) ++ ")")
