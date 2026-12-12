-- SPDX-License-Identifier: Apache-2.0
-- | Triad for 'JvmProductionJarInputs.loadProductionJarSpec' (packinputs38), public API only.
-- (R) all envs unset refuses naming the first variable although valid fixtures exist: no fallback;
--     empty native assets array and malformed asset rows now refuse (nativeassets40).
-- (+) synthetic tree loads to the exact spec (Main/main, empty envelopes); five path arguments
--     (boot rts bcprov native licenses) run the same load against real read-only inputs.
-- (-) unset/empty/wrong-typed envs, RTS without JarMain/classes, bcprov with no kept entries,
--     native dir without a valid native.json (bad shape/hash, missing library, duplicate or
--     missing signal binding), empty licenses, and missing/directory/garbage/empty/misplaced-class
--     boot jars refuse.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- -inative-hs/codegen JvmProductionJarInputsCheck.hs [boot.jar rts bcprov native licenses]
module Main (main) where
import Control.Exception (bracket)
import System.Posix.Temp (mkdtemp)
import Control.Monad (unless)
import Data.Char (ord)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf)
import qualified Data.ByteString as BS
import ExecutableJarAssembler (ExecutableJarSpec (..))
import JarWriter (writeJar)
import JvmProductionJarInputs (loadProductionJarSpec)
import JvmProductionLower (lowerProductionArchiveWith)
import MstgAst
import MstgCasHasher (hashRaw, hashToHex)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getArgs, lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
bytesOf :: String -> BS.ByteString
bytesOf = BS.pack . map (fromIntegral . ord)
classBytes :: BS.ByteString
classBytes = BS.pack [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 69]
jarBytes :: [(String, BS.ByteString)] -> BS.ByteString
jarBytes rows = either (const BS.empty) id (writeJar Nothing rows)
manBytes :: BS.ByteString
manBytes = bytesOf "Manifest-Version: 1.0\r\n"
vRts, vBc, vNat, vLic :: String
vRts = "GHC_JVM_RTS_CLASSES"; vBc = "GHC_JVM_BCPROV_JAR"
vNat = "GHC_JVM_NATIVE_DIR"; vLic = "GHC_JVM_LICENSES_DIR"
envNames :: [String]
envNames = [vRts, vBc, vNat, vLic]
-- Real production archive (STORED paired class+manifest) via the
-- public lowering path: the snapshot loader strict-validates it.
top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just "main") (Just m) ns n Nothing Nothing
bootModule :: MstgModule
bootModule = MstgModule
  { mstgUnit = "main", mstgName = "Main", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top "Main" "d" "MkT") (top "Main" "t" "T") 1 1
      (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [MstgBind
      (MstgBinder (top "Main" "v" "val") [MstgRep "lifted"] Nothing)
      (MClosure "updatable" "caf" [] []
        (MCon (top "Main" "d" "MkT") [MLitArg (NumberLit "word" "7")])
        (Just [MstgRep "lifted"]) Nothing)]] }
realBootJar :: BS.ByteString
realBootJar = case lowerProductionArchiveWith [] [bootModule] of
  Right (_, jar) -> jar; Left _ -> BS.empty
natLibBytes :: BS.ByteString
natLibBytes = bytesOf "fixture-lib"
natLibSha :: String
natLibSha = hashToHex (hashRaw natLibBytes)
natRow :: String -> String -> String -> String
natRow p sha role =
  "{\"path\":\"" ++ p ++ "\",\"sha256\":\"" ++ sha ++ "\",\"role\":\"" ++ role ++ "\"}"
natIndex :: [String] -> BS.ByteString
natIndex rows = bytesOf ("{\"schema\":1,\"assets\":[" ++ intercalate "," rows ++ "]}")
natGoodPath :: String
natGoodPath = "native/darwin64/libposixsignal.dylib"
data Fx = Fx { fxBoot, fxBadPlacement, fxGarbage, fxEmptyBoot, fxRts, fxRtsEmpty, fxRtsNoMain
             , fxBcprov, fxBcprovEmpty, fxNative, fxNativeNoIndex, fxNativeBad
             , fxNativeEmpty, fxNativeBadRow, fxNativeBadHash, fxNativeMissing
             , fxNativeDup, fxNativeNoSignal
             , fxLicenses, fxLicensesEmpty, fxFile :: FilePath }
mkFx :: FilePath -> IO Fx
mkFx root = do
  let d rel = createDirectoryIfMissing True (root </> rel)
      w rel b = BS.writeFile (root </> rel) b
  mapM_ d ["rts/ghcjvm/rts", "rtsEmpty", "rtsNoMain/ghcjvm/rts", "native/native/darwin64",
           "nativeNoIndex/native", "nativeBad", "nativeEmpty", "nativeBadRow/native/darwin64",
           "nativeBadHash/native/darwin64", "nativeMissing", "nativeDup/native/darwin64",
           "nativeNoSignal/native/darwin64", "licenses", "licensesEmpty"]
  w "boot.jar" realBootJar
  w "bad-placement.jar" (jarBytes [("META-INF/Evil.class", classBytes), ("hs/Main.class", classBytes)])
  w "garbage.jar" (bytesOf "not a zip archive"); w "empty.jar" BS.empty
  w "rts/ghcjvm/rts/JarMain.class" classBytes
  w "rtsNoMain/ghcjvm/rts/Other.class" classBytes
  w "bcprov.jar" (jarBytes [("org/bouncycastle/X.class", classBytes), ("META-INF/MANIFEST.MF", manBytes)])
  w "bcprov-empty.jar" (jarBytes [("META-INF/MANIFEST.MF", manBytes)])
  w "native/native.json" (natIndex [natRow natGoodPath natLibSha "signal"])
  w "native/native/darwin64/libposixsignal.dylib" natLibBytes
  w "nativeNoIndex/native/libx.dylib" (bytesOf "fixture-lib")
  w "nativeBad/native.json" (bytesOf "{}"); w "licenses/LICENSE" (bytesOf "fixture license")
  w "nativeEmpty/native.json" (natIndex [])
  w "nativeBadRow/native.json" (bytesOf "{\"schema\":1,\"assets\":[{\"path\":\"native/darwin64/libposixsignal.dylib\",\"sha256\":123,\"role\":\"signal\"}]}")
  w "nativeBadRow/native/darwin64/libposixsignal.dylib" natLibBytes
  w "nativeBadHash/native.json" (natIndex [natRow natGoodPath (replicate 64 '0') "signal"])
  w "nativeBadHash/native/darwin64/libposixsignal.dylib" natLibBytes
  w "nativeMissing/native.json" (natIndex [natRow natGoodPath natLibSha "signal"])
  w "nativeDup/native.json" (natIndex [natRow natGoodPath natLibSha "signal"
    , natRow "native/darwin64/libother.dylib" natLibSha "signal"])
  w "nativeDup/native/darwin64/libposixsignal.dylib" natLibBytes
  w "nativeDup/native/darwin64/libother.dylib" natLibBytes
  w "nativeNoSignal/native.json" (natIndex [natRow natGoodPath natLibSha "term"])
  w "nativeNoSignal/native/darwin64/libposixsignal.dylib" natLibBytes
  w "afile" (bytesOf "regular file")
  let p rel = root </> rel
  return Fx { fxBoot = p "boot.jar", fxBadPlacement = p "bad-placement.jar", fxGarbage = p "garbage.jar"
    , fxEmptyBoot = p "empty.jar", fxRts = p "rts", fxRtsEmpty = p "rtsEmpty", fxRtsNoMain = p "rtsNoMain"
    , fxBcprov = p "bcprov.jar", fxBcprovEmpty = p "bcprov-empty.jar", fxNative = p "native"
    , fxNativeNoIndex = p "nativeNoIndex", fxNativeBad = p "nativeBad"
    , fxNativeEmpty = p "nativeEmpty", fxNativeBadRow = p "nativeBadRow"
    , fxNativeBadHash = p "nativeBadHash", fxNativeMissing = p "nativeMissing"
    , fxNativeDup = p "nativeDup", fxNativeNoSignal = p "nativeNoSignal", fxLicenses = p "licenses"
    , fxLicensesEmpty = p "licensesEmpty", fxFile = p "afile" }
check :: IORef Int -> String -> Bool -> IO ()
check failures label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  unless ok (modifyIORef' failures (+ 1))
expectLeft :: IORef Int -> String -> String -> Either String ExecutableJarSpec -> IO ()
expectLeft failures label needle result = check failures label $ case result of
  Left why -> needle `isInfixOf` why
  Right _ -> False
main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  bracket (mkdtemp (tmp </> "ghc-jvm-jarinputs-check.")) removeDirectoryRecursive exercise

exercise :: FilePath -> IO ()
exercise root = do
  failures <- newIORef 0
  fx <- mkFx root
  saved <- mapM (\v -> fmap (v,) (lookupEnv v)) envNames
  let restoreOne (v, Just val) = setEnv v val
      restoreOne (v, Nothing) = unsetEnv v
      restore = mapM_ restoreOne saved
      setValid = mapM_ (uncurry setEnv)
        [(vRts, fxRts fx), (vBc, fxBcprov fx), (vNat, fxNative fx), (vLic, fxLicenses fx)]
      specFor boot rts bc nat lic = ExecutableJarSpec
        { ejsBootArchiveJar = boot, ejsEnvelopes = [], ejsEntryModuleName = "Main"
        , ejsEntrySymbol = "main", ejsRtsClassesDir = rts, ejsBcprovJar = bc
        , ejsNativeDir = Just nat, ejsLicensesDir = Just lic }
      neg label needle tweak boot = do
        setValid; _ <- tweak
        result <- loadProductionJarSpec boot
        expectLeft failures label needle result
        restore
  setValid
  pos <- loadProductionJarSpec (fxBoot fx)
  check failures "positive synthetic spec"
    (pos == Right (specFor (fxBoot fx) (fxRts fx) (fxBcprov fx) (fxNative fx) (fxLicenses fx)))
  neg "regression unset refuses" vRts (mapM_ unsetEnv envNames) (fxBoot fx)
  mapM_ (\v -> neg ("unset " ++ v) v (unsetEnv v) (fxBoot fx)) envNames
  neg "empty bcprov env refuses" vBc (setEnv vBc "") (fxBoot fx)
  neg "rts env is a file" vRts (setEnv vRts (fxFile fx)) (fxBoot fx)
  neg "bcprov env is a directory" vBc (setEnv vBc (fxRts fx)) (fxBoot fx)
  neg "native env is a file" vNat (setEnv vNat (fxFile fx)) (fxBoot fx)
  neg "licenses env is a file" vLic (setEnv vLic (fxFile fx)) (fxBoot fx)
  neg "rts empty dir" vRts (setEnv vRts (fxRtsEmpty fx)) (fxBoot fx)
  neg "rts lacks JarMain" "JarMain" (setEnv vRts (fxRtsNoMain fx)) (fxBoot fx)
  neg "bcprov contributes nothing" vBc (setEnv vBc (fxBcprovEmpty fx)) (fxBoot fx)
  neg "native lacks native.json" "native.json" (setEnv vNat (fxNativeNoIndex fx)) (fxBoot fx)
  neg "native.json lacks index" "native.json" (setEnv vNat (fxNativeBad fx)) (fxBoot fx)
  neg "regression empty assets refuses" "empty assets" (setEnv vNat (fxNativeEmpty fx)) (fxBoot fx)
  neg "malformed asset row refuses" "native.json" (setEnv vNat (fxNativeBadRow fx)) (fxBoot fx)
  neg "bad hash refuses" "sha256 mismatch" (setEnv vNat (fxNativeBadHash fx)) (fxBoot fx)
  neg "missing library refuses" natGoodPath (setEnv vNat (fxNativeMissing fx)) (fxBoot fx)
  neg "duplicate signal refuses" "signal" (setEnv vNat (fxNativeDup fx)) (fxBoot fx)
  neg "no signal binding refuses" "signal" (setEnv vNat (fxNativeNoSignal fx)) (fxBoot fx)
  neg "licenses empty dir" vLic (setEnv vLic (fxLicensesEmpty fx)) (fxBoot fx)
  neg "boot jar missing" "boot jar" (return ()) (root </> "no-such.jar")
  neg "boot jar is a directory" "boot jar" (return ()) (fxRts fx)
  neg "boot jar garbage" "boot jar" (return ()) (fxGarbage fx)
  neg "boot jar empty" "boot jar" (return ()) (fxEmptyBoot fx)
  neg "boot jar misplaced class" "class outside" (return ()) (fxBadPlacement fx)
  args <- getArgs
  case args of
    [boot, rts, bc, nat, lic] -> do
      setEnv vRts rts; setEnv vBc bc; setEnv vNat nat; setEnv vLic lic
      real <- loadProductionJarSpec boot
      check failures "positive real inputs" (real == Right (specFor boot rts bc nat lic))
    _ -> putStrLn "SKIP real-input leg (pass boot rts bcprov native licenses as arguments)"
  restore
  n <- readIORef failures
  unless (n == 0) $ do
    putStrLn (show n ++ " check(s) failed"); exitFailure
  putStrLn "ALL CHECKS PASSED"
