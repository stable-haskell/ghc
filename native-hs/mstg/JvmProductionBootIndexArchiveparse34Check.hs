-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for 'JvmProductionBootIndex' (bootindexclass36):
-- real class/manifest bytes come from the production emitter
-- ('JvmProductionLower.lowerProductionArchive'); no fake classes.
-- (R) 8-byte CAFEBABE, arbitrary bytes, a version-corrupted real
-- sibling and a real class under the wrong owner refuse;
-- (+) production jars decode path-sorted, shared constructor rows
-- repeating across manifests are accepted;
-- (-) wrong-unit binding, duplicate identity, CRC corruption,
-- duplicates, owner/derivation mismatches, non-canonical or
-- non-UTF-8 manifests, DEFLATED shape and unpaired entries refuse.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg -inative-hs/codegen
-- JvmProductionBootIndexArchiveparse34Check.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isSuffixOf)
import qualified Data.ByteString as BS
import JarWriter (ZipEntryRaw (..), decodeNameBytes, readZipEntriesRaw, writeJar, writeJarRaw)
import qualified LinkMetadata as LM
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower (lowerProductionArchive)
import MstgAst
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
bytesOf :: String -> BS.ByteString
bytesOf = BS.pack . map (fromIntegral . ord)
top :: String -> String -> String -> String -> MstgIdent
top u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
binder :: String -> String -> String -> String -> [String] -> MstgBinder
binder u m ns n reps = MstgBinder (top u m ns n) (map MstgRep reps) Nothing
mkMod :: String -> String -> MstgExpr -> MstgModule
mkMod u m body = MstgModule { mstgUnit = u, mstgName = m, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = [], mstgDataCons = []
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [fun]] }
  where fun = MstgBind (binder u m "v" "f" []) (MClosure "reentrant" "" []
          [binder u m "v" "x" ["lifted"]] body (Just [MstgRep "lifted"]) Nothing)
mainMod, libMod, maixMod :: MstgModule
mainMod = mkMod "main" "Main" (MApp (top "ghc-internal" "GHC.Internal.Num" "v" "+")
  [MVarArg (top "main" "Main" "v" "x")])
libMod = mkMod "tu" "Lib" (MVar (top "tu" "Lib" "v" "x"))
maixMod = mkMod "main" "Maix" (MVar (top "main" "Maix" "v" "x"))
archiveOf :: [MstgModule] -> BS.ByteString
archiveOf mods = case lowerProductionArchive mods of
  Right (_, jar) -> jar
  Left _ -> BS.empty
rowsOf :: BS.ByteString -> [(String, BS.ByteString)]
rowsOf jar = case readZipEntriesRaw jar of
  Right es -> [(zerPath e, zerPayload e) | e <- es]
  Left _ -> []
jarOf :: [(String, BS.ByteString)] -> BS.ByteString
jarOf rows = case writeJar Nothing rows of
  Right b -> b
  Left _ -> BS.empty
jarMain, jarTwo, jarMaix :: BS.ByteString
jarMain = archiveOf [mainMod]; jarTwo = archiveOf [mainMod, libMod]; jarMaix = archiveOf [mainMod, maixMod]
rowsMain, rowsTwo, rowsMaix :: [(String, BS.ByteString)]
rowsMain = rowsOf jarMain; rowsTwo = rowsOf jarTwo; rowsMaix = rowsOf jarMaix
realClass :: BS.ByteString
realClass = case [b | (p, b) <- rowsMain, ".class" `isSuffixOf` p] of
  (b : _) -> b; [] -> BS.empty
mainManifest :: LM.Manifest
mainManifest = case [m | (p, b) <- rowsMain, ".link.json" `isSuffixOf` p, Right t <- [decodeNameBytes b], Right m <- [LM.decodeManifest t]] of
  (m : _) -> m; [] -> LM.Manifest "main" "Main" "hs/main/Main" [] [] [] [] []
manifestBytesOf :: LM.Manifest -> BS.ByteString
manifestBytesOf = bytesOf . LM.encodeManifest
setRow :: String -> BS.ByteString -> [(String, BS.ByteString)] -> [(String, BS.ByteString)]
setRow path bytes rows = [(p, if p == path then bytes else b) | (p, b) <- rows]
mapManifest :: String -> (LM.Manifest -> LM.Manifest) -> [(String, BS.ByteString)] -> [(String, BS.ByteString)]
mapManifest path f rows = case lookup path rows >>= either (const Nothing) Just . decodeNameBytes of
  Just b -> case LM.decodeManifest b of
    Right m -> setRow path (manifestBytesOf (f m)) rows
    Left _ -> rows
  Nothing -> rows
replaceAll :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
replaceAll needle repl bs = go bs
  where go b | BS.null b = BS.empty
             | needle `BS.isPrefixOf` b = BS.append repl (go (BS.drop (BS.length needle) b))
             | otherwise = BS.cons (BS.index b 0) (go (BS.tail b))
sharedCtor :: LM.Constructor
sharedCtor = LM.Constructor (LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing) 1 ["int"]
addShared :: LM.Manifest -> LM.Manifest
addShared m = m { LM.manifestConstructors = [sharedCtor] }
setBindingUnit :: String -> LM.Binding -> LM.Binding
setBindingUnit u b = b { LM.bindingId = (LM.bindingId b) { LM.identUnit = u } }
wrongUnitJar, wrongOwnerJar, dupIdentityJar, sharedCtorJar :: BS.ByteString
wrongUnitJar = jarOf (mapManifest "hs/main/Main.link.json"
  (\m -> m { LM.manifestBindings = map (setBindingUnit "other") (LM.manifestBindings m) }) rowsMain)
wrongOwnerJar = jarOf [("hs/main/Lib.class", realClass), ("hs/main/Lib.link.json", manifestBytesOf mainManifest)]
dupIdentityJar = jarOf (mapManifest "hs/main/Maix.link.json"
  (\m -> m { LM.manifestBindings = map (\b -> b { LM.bindingId = rootId }) (LM.manifestBindings m) })
  (mapManifest "hs/main/Main.link.json"
    (\m -> m { LM.manifestBindings = map (\b -> b { LM.bindingId = rootId }) (LM.manifestBindings m) }) rowsMaix))
  where rootId = LM.Identity "binding" "main" ":Main" "main" "v" Nothing Nothing
sharedCtorJar = jarOf (mapManifest "hs/tu/Lib.link.json" addShared
  (mapManifest "hs/main/Main.link.json" addShared rowsTwo))
corruptClass :: BS.ByteString
corruptClass = BS.pack (take 7 (BS.unpack realClass) ++ [0] ++ drop 8 (BS.unpack realClass))
header8 :: BS.ByteString
header8 = BS.pack [202, 254, 186, 190, 0, 0, 0, 69]
deflatedJar :: BS.ByteString
deflatedJar = case writeJarRaw
    [ ZipEntryRaw "hs/main/Main.class" 8 0 (fromIntegral (BS.length realClass)) realClass
    , ZipEntryRaw "hs/main/Main.link.json" 8 0 (fromIntegral (BS.length mb)) mb ] of
    Right b -> b; Left _ -> BS.empty
  where mb = manifestBytesOf mainManifest
type Check = (String, Bool, String)
eqCase :: (Eq a, Show a) => String -> a -> a -> Check
eqCase name expected actual = (name, actual == expected, "expected=" ++ show expected ++ " actual=" ++ show actual)
leftCase :: String -> Either String [LM.Manifest] -> Check
leftCase name res = case res of
  Left err -> (name, True, err)
  Right _ -> (name, False, "unexpectedly accepted")
modulesOf :: Either String [LM.Manifest] -> Either String [String]
modulesOf = fmap (map LM.manifestModule)
-- Exercise the byte cursor boundary through a real archive. The strict
-- UTF-8 check must cover even the suffix after an earlier grammar error.
withManifestBytes :: BS.ByteString -> Either String [LM.Manifest]
withManifestBytes payload =
  readProductionBootIndex (jarOf (setRow "hs/main/Main.link.json" payload rowsMain))

badUtf8 :: Either String [String]
badUtf8 = Left ("production-boot-index: manifest \"hs/main/Main.link.json\""
  ++ " is not strict UTF-8: jar writer: zip reader: malformed entry name")

checks :: [Check]
checks =
  [ leftCase "R-eight-byte-cafebabe" (readProductionBootIndex (jarOf (setRow "hs/main/Main.class" header8 rowsMain)))
  , leftCase "R-arbitrary-class-bytes" (readProductionBootIndex (jarOf (setRow "hs/main/Main.class" (bytesOf "not a class file at all......") rowsMain)))
  , leftCase "R-corrupted-real-class" (readProductionBootIndex (jarOf (setRow "hs/main/Main.class" corruptClass rowsMain)))
  , leftCase "-wrong-class-owner" (readProductionBootIndex wrongOwnerJar)
  , leftCase "-wrong-unit-binding" (readProductionBootIndex wrongUnitJar)
  , eqCase "+single-modules" (Right ["Main"]) (modulesOf (readProductionBootIndex jarMain))
  , eqCase "+two-modules-path-order" (Right ["Main", "Lib"]) (modulesOf (readProductionBootIndex jarTwo))
  , eqCase "+shared-constructor-rows" (Right ["Main", "Lib"]) (modulesOf (readProductionBootIndex sharedCtorJar))
  , leftCase "-duplicate-binding-identity" (readProductionBootIndex dupIdentityJar)
  , leftCase "-corrupt-payload-crc" (readProductionBootIndex (replaceAll (bytesOf "ghc-jvm-link") (bytesOf "ghc-jvm-lini") jarMain))
  , leftCase "-duplicate-path" (readProductionBootIndex (replaceAll (bytesOf "hs/main/Maix.class") (bytesOf "hs/main/Main.class") jarMaix))
  , leftCase "-wrong-manifest-owner" (readProductionBootIndex (jarOf (mapManifest "hs/main/Main.link.json" (\m -> m { LM.manifestClass = "hs/main/Wrong" }) rowsMain)))
  , leftCase "-unit-derivation-mismatch" (readProductionBootIndex (jarOf (mapManifest "hs/main/Main.link.json"
      (\m -> m { LM.manifestUnit = "other", LM.manifestBindings = map (setBindingUnit "other") (LM.manifestBindings m) }) rowsMain)))
  , leftCase "-noncanonical-manifest" (readProductionBootIndex (jarOf (setRow "hs/main/Main.link.json" (BS.cons 32 (manifestBytesOf mainManifest)) rowsMain)))
  , eqCase "+supplementary-utf8-binding" (Right ["\x1f600"])
      (fmap (map (LM.identName . LM.bindingId) . concatMap LM.manifestBindings)
        (withManifestBytes (replaceAll (bytesOf "\"name\":\"f\"")
          (BS.concat [bytesOf "\"name\":\"", BS.pack [240,159,152,128], bytesOf "\""])
          (manifestBytesOf mainManifest))))
  , eqCase "-grammar-error-before-malformed-utf8" badUtf8
      (modulesOf (withManifestBytes (BS.pack [33,255])))
  , eqCase "R-bom-before-malformed-utf8" badUtf8
      (modulesOf (withManifestBytes (BS.pack [239,187,191,255])))
  , leftCase "-invalid-utf8-manifest" (readProductionBootIndex (jarOf (setRow "hs/main/Main.link.json" (BS.pack [0xff, 0xfe]) rowsMain)))
  , leftCase "-bridge-rt-class" (readProductionBootIndex (jarOf (setRow "hs/main/Main.class" (bytesOf "xxbridge/rt/Fake........") rowsMain)))
  , leftCase "-empty-class" (readProductionBootIndex (jarOf (setRow "hs/main/Main.class" BS.empty rowsMain)))
  , leftCase "-meta-inf-entry" (readProductionBootIndex (jarOf (rowsMain ++ [("META-INF/MANIFEST.MF", bytesOf "Manifest-Version: 1.0")])))
  , leftCase "-orphan-class" (readProductionBootIndex (jarOf (rowsMain ++ [("hs/main/Orphan.class", realClass)])))
  , leftCase "-missing-class-sibling" (readProductionBootIndex (jarOf [r | r@(p, _) <- rowsMain, p /= "hs/main/Main.class"]))
  , leftCase "-deflated-boot-shape" (readProductionBootIndex deflatedJar) ]
main :: IO ()
main = do
  let failures = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionBootIndexArchiveparse34Check ok=" ++ show (length checks))
