-- SPDX-License-Identifier: Apache-2.0
-- | Snapshot triad (snap43), public APIs only: one read validates
-- and packages the SAME immutable boot/RTS/bcprov/native/license
-- bytes. (R) swap every input file after load: packaging still
-- yields the pre-swap bytes (previously each path was re-read at
-- assembly, so swapped bytes would enter the JAR).
-- (+) snapshot of a real lowered boot archive packages the root
--     archive with boot/RTS/bcprov/native/license markers intact.
-- (-) a boot swapped before load to carry META-INF/MANIFEST.MF
--     refuses strict validation (never stripped first); a symlink
--     in licenses and a native hash mismatch refuse at load.
-- (+) packageProductionExecutableSnapshotForUnit packages a named
--     c/:Main.main root only when selected == captured == manifest
--     == entry.json unit, and "main" stays byte-identical to the
--     legacy API; (-) foreign, missing, duplicate, ambiguous and
--     empty-unit roots refuse.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg -inative-hs/codegen
-- JvmProductionJarSnapshotSnap43Check.hs [boot.jar]
module Main (main) where
import Control.Exception (bracket)
import Control.Monad (unless)
import Data.Char (ord)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import JarWriter (ZipEntryRaw (..), decodeNameBytes, readZipEntriesRaw, writeJar)
import qualified LinkMetadata as LM
import JvmProductionExecutable (packageProductionExecutableSnapshot,
                                packageProductionExecutableSnapshotForUnit)
import JvmProductionJarInputs (loadProductionJarSnapshot, loadPinnedProductionJarSnapshot)
import JvmProductionLower (lowerProductionArchiveWith)
import MstgAst
import MstgCasHasher (hashRaw, hashToHex)
import System.Directory (createDirectoryIfMissing,
                         getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getArgs, lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink)
import System.Posix.Temp (mkdtemp)
bytesOf :: String -> BS.ByteString
bytesOf = BS.pack . map (fromIntegral . ord)
top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just "main") (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
cafBind :: MstgBind
cafBind = MstgBind (binder (top "Main" "v" "val") ["lifted"])
  (MClosure "updatable" "caf" [] [] (MCon (top "Main" "d" "MkT")
    [MLitArg (NumberLit "word" "7")]) (Just [MstgRep "lifted"]) Nothing)
rootBind :: MstgBind
rootBind = MstgBind (binder (top ":Main" "v" "main") ["lifted"])
  (MClosure "reentrant" "" [] [binder (loc "s" 0) ["void"]]
    (MVar (top "Main" "v" "val")) (Just [MstgRep "lifted"]) Nothing)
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
topU :: String -> String -> String -> String -> MstgIdent
topU u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
cafBindU :: String -> MstgBind
cafBindU u = MstgBind (binder (topU u "Main" "v" "val") ["lifted"])
  (MClosure "updatable" "caf" [] [] (MCon (topU u "Main" "d" "MkT")
    [MLitArg (NumberLit "word" "7")]) (Just [MstgRep "lifted"]) Nothing)
rootBindU :: String -> MstgBind
rootBindU u = MstgBind (binder (topU u ":Main" "v" "main") ["lifted"])
  (MClosure "reentrant" "" [] [binder (loc "s" 0) ["void"]]
    (MVar (topU u "Main" "v" "val")) (Just [MstgRep "lifted"]) Nothing)
modWithU :: String -> [MstgBind] -> MstgModule
modWithU u binds = (modWith binds)
  { mstgUnit = u
  , mstgDataCons = [MstgDataCon (topU u "Main" "d" "MkT") (topU u "Main" "t" "T") 1 1
      (FieldReps [MstgRep "word"])] }
namedMods, namedNoRootMods :: [MstgModule]
namedMods = [modWithU "c" [rootBindU "c", cafBindU "c"]]
namedNoRootMods = [modWithU "c" [cafBindU "c"]]
namedJar, namedNoRootJar, dupNamedJar :: BS.ByteString
namedJar = archiveOf namedMods
namedNoRootJar = archiveOf namedNoRootMods
namedRootIdentity :: LM.Identity
namedRootIdentity = LM.Identity "binding" "c" ":Main" "main" "v" Nothing Nothing
dupNamedJar = jarOf (mapNamedManifest dupRoot (rowsOf namedJar))
  where
    dupRoot m = m { LM.manifestBindings = LM.manifestBindings m
        ++ [b | b <- LM.manifestBindings m, LM.bindingId b == namedRootIdentity] }
mapNamedManifest :: (LM.Manifest -> LM.Manifest)
  -> [(String, BS.ByteString)] -> [(String, BS.ByteString)]
mapNamedManifest f rows =
  [(p, if p == "hs/c/Main.link.json" then maybe b id (enc b) else b) | (p, b) <- rows]
  where enc b = case decodeNameBytes b >>= LM.decodeManifest of
          Right m -> Just (bytesOf (LM.encodeManifest (f m))); Left _ -> Nothing
entryUnitOf :: BS.ByteString -> Maybe String
entryUnitOf jar = case [b | (p, b) <- rowsOf jar, p == "META-INF/ghcjvm/entry.json"] of
  [b] -> case decodeNameBytes b >>= LM.parseCanonical of
           Right (LM.JObj kvs) -> case lookup "entry" kvs of
             Just (LM.JObj ikvs) -> case lookup "unit" ikvs of
               Just (LM.JStr u) -> Just u; _ -> Nothing
             _ -> Nothing
           _ -> Nothing
  _ -> Nothing
classBytes :: BS.ByteString
classBytes = BS.pack [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 69]
jarOf :: [(String, BS.ByteString)] -> BS.ByteString
jarOf rows = case writeJar Nothing rows of Right b -> b; Left _ -> BS.empty
rowsOf :: BS.ByteString -> [(String, BS.ByteString)]
rowsOf jar = case readZipEntriesRaw jar of
  Right es -> [(zerPath e, zerPayload e) | e <- es]; Left _ -> []
check :: IORef Int -> String -> Bool -> IO ()
check failures label ok =
  unless ok (modifyIORef' failures (+ 1)) >> putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
isLeft :: Either String a -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
envNames :: [String]
envNames = ["GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR"]
main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  bracket (mkdtemp (tmp </> "ghc-jvm-snap43.")) removeDirectoryRecursive exercise
exercise :: FilePath -> IO ()
exercise root = do
  failures <- newIORef 0
  let rts = root </> "rts"; nat = root </> "native"; lic = root </> "licenses"
      boot = root </> "boot.jar"; bc = root </> "bcprov.jar"
      -- Boot and application classes must have disjoint owners.
      bootJar = archiveOf [(modWith []) { mstgName = "Library", mstgDataCons = []
        , mstgItems = [MStringItem (binder (top "Library" "v" "literal") ["addr"]) "6162"] }]
      rootMods = [modWith [rootBind, cafBind]]
      rootJar = archiveOf rootMods
      natLib = bytesOf "fixture-lib"
      natIdx = bytesOf ("{\"schema\":1,\"assets\":[{\"path\":\"native/darwin64/libposixsignal.dylib\",\"sha256\":\"" ++ hashToHex (hashRaw natLib) ++ "\",\"role\":\"signal\"}]}")
  mapM_ (createDirectoryIfMissing True)
    [rts </> "ghcjvm/rts", nat </> "native/darwin64", lic]
  BS.writeFile boot bootJar
  BS.writeFile (rts </> "ghcjvm/rts/JarMain.class") classBytes
  BS.writeFile (rts </> "ghcjvm/rts/Other.class") classBytes
  BS.writeFile bc (jarOf [("org/bouncycastle/X.class", classBytes)])
  BS.writeFile (nat </> "native.json") natIdx
  BS.writeFile (nat </> "native/darwin64/libposixsignal.dylib") natLib
  BS.writeFile (lic </> "LICENSE") (bytesOf "fixture license")
  saved <- mapM (\v -> fmap (v,) (lookupEnv v)) envNames
  setEnv "GHC_JVM_RTS_CLASSES" rts; setEnv "GHC_JVM_BCPROV_JAR" bc
  setEnv "GHC_JVM_NATIVE_DIR" nat; setEnv "GHC_JVM_LICENSES_DIR" lic
  -- The synthetic, structurally valid provider is not the Nix artifact.
  wrongProvider <- loadPinnedProductionJarSnapshot boot
  check failures "-provider-sha" (case wrongProvider of
    Left e -> "SHA-256" `isInfixOf` e
    Right _ -> False)
  BS.writeFile (nat </> "unindexed") natLib
  extra <- loadProductionJarSnapshot boot
  check failures "-unindexed-native" (case extra of
    Left e -> "outside native.json" `isInfixOf` e
    Right _ -> False)
  removeFile (nat </> "unindexed")
  snapE <- loadProductionJarSnapshot boot
  check failures "+snapshot loads strict boot" (not (isLeft snapE))
  case snapE of
    Left _ -> pure ()
    Right snap -> do
      let out1 = packageProductionExecutableSnapshot snap rootMods rootJar
      check failures "+snapshot packages executable" (not (isLeft out1))
      case out1 of
        Right bytes1 -> do
          let rows = rowsOf bytes1
              has p = any ((== p) . fst) rows
          check failures "+markers present"
            (has "META-INF/MANIFEST.MF" && has "ghcjvm/rts/JarMain.class"
              && has "org/bouncycastle/X.class" && has "NATIVE/native/darwin64/libposixsignal.dylib"
              && has "META-INF/ghcjvm/licenses/LICENSE" && has "META-INF/ghcjvm/entry.json"
              && any (\(_, b) -> b == bytesOf "fixture license") rows)
          -- (R) swap every input after load; snapshot must be immune.
          BS.writeFile boot (bytesOf "not a zip anymore")
          BS.writeFile (rts </> "ghcjvm/rts/JarMain.class") (bytesOf "swapped-main")
          BS.writeFile bc (bytesOf "swapped bcprov")
          BS.writeFile (nat </> "native/darwin64/libposixsignal.dylib") (bytesOf "swapped-lib")
          BS.writeFile (lic </> "LICENSE") (bytesOf "swapped license")
          let out2 = packageProductionExecutableSnapshot snap rootMods rootJar
          check failures "R-swap-after-load-same-bytes" (out2 == Right bytes1)
        Left why -> putStrLn why >> check failures "+markers present" False
      -- Selected home unit (ForUnit): named c/:Main.main packages only
      -- when selected == captured == manifest == entry unit; the
      -- "main" default is byte-identical to the legacy snapshot API.
      let outNamed = packageProductionExecutableSnapshotForUnit "c" False Nothing
            snap namedMods namedJar
      check failures "+forunit-named-packages" (not (isLeft outNamed))
      case outNamed of
        Right bytesN -> check failures "+forunit-entry-unit-c"
          (entryUnitOf bytesN == Just "c")
        Left why -> putStrLn why >> check failures "+forunit-entry-unit-c" False
      check failures "R-forunit-main-default-bytes"
        (packageProductionExecutableSnapshotForUnit "main" False Nothing
          snap rootMods rootJar == out1)
      check failures "-forunit-foreign-main"
        (isLeft (packageProductionExecutableSnapshotForUnit "c" False Nothing
          snap rootMods rootJar))
      check failures "-forunit-selected-main-foreign-named"
        (isLeft (packageProductionExecutableSnapshotForUnit "main" False Nothing
          snap namedMods namedJar))
      check failures "-forunit-manifest-unit-mismatch"
        (isLeft (packageProductionExecutableSnapshotForUnit "c" False Nothing
          snap namedMods rootJar))
      check failures "-forunit-missing-manifest-root"
        (isLeft (packageProductionExecutableSnapshotForUnit "c" False Nothing
          snap namedMods namedNoRootJar))
      check failures "-forunit-missing-captured-root"
        (isLeft (packageProductionExecutableSnapshotForUnit "c" False Nothing
          snap namedNoRootMods namedJar))
      check failures "-forunit-ambiguous-captured"
        (isLeft (packageProductionExecutableSnapshotForUnit "c" False Nothing
          snap (namedMods ++ namedMods) namedJar))
      check failures "-forunit-duplicate-root"
        (isLeft (packageProductionExecutableSnapshotForUnit "c" False Nothing
          snap namedMods dupNamedJar))
      check failures "-forunit-empty-unit"
        (isLeft (packageProductionExecutableSnapshotForUnit "" False Nothing
          snap namedMods namedJar))
  -- (-) boot swapped BEFORE load carrying a manifest: strict refuse.
  BS.writeFile boot (jarOf (("META-INF/MANIFEST.MF", bytesOf "Manifest-Version: 1.0\r\n") : rowsOf bootJar))
  badBoot <- loadProductionJarSnapshot boot
  check failures "-manifest-boot-refused" (isLeft badBoot
    && case badBoot of Left e -> "META-INF/MANIFEST.MF" `isInfixOf` e; Right _ -> False)
  BS.writeFile boot bootJar
  BS.writeFile bc (jarOf [("org/bouncycastle/X.class", classBytes)])
  BS.writeFile (nat </> "native/darwin64/libposixsignal.dylib") (bytesOf "evil-lib")
  BS.writeFile (rts </> "ghcjvm/rts/JarMain.class") (bytesOf "invalid")
  badRts <- loadProductionJarSnapshot boot
  check failures "-swapped-RTS-before-load" (case badRts of
    Left e -> "missing class header" `isInfixOf` e
    Right _ -> False)
  BS.writeFile (rts </> "ghcjvm/rts/JarMain.class") classBytes
  badNat <- loadProductionJarSnapshot boot
  check failures "-native-hash-mismatch-refused" (isLeft badNat)
  BS.writeFile (nat </> "native/darwin64/libposixsignal.dylib") natLib
  createSymbolicLink (lic </> "LICENSE") (lic </> "LINK")
  badLink <- loadProductionJarSnapshot boot
  check failures "-license-symlink-refused" (isLeft badLink)
  args <- getArgs
  case args of
    [realBoot] -> do
      removeFile (lic </> "LINK")
      BS.writeFile bc (jarOf [("org/bouncycastle/X.class", classBytes)])
      real <- loadProductionJarSnapshot realBoot
      check failures "+real-production-boot-loads" (not (isLeft real))
    _ -> putStrLn "SKIP real-boot leg (pass a production STORED boot.jar)"
  mapM_ (\(v, mv) -> maybe (unsetEnv v) (setEnv v) mv) saved
  n <- readIORef failures
  unless (n == 0) exitFailure
  putStrLn "ALL CHECKS PASSED"
