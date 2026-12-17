-- SPDX-License-Identifier: Apache-2.0
-- | Triad for 'PixelEpoch' (warm Pixel daemon epoch guard).
--
-- Regression: before this guard a warm daemon kept serving after
-- the boot jar, RTS tree, or role environment changed underneath
-- it; R1 mutates the boot jar same-size after capture and requires
-- 'checkPixelEpoch' to refuse. Positive (+): a complete fixture
-- captures and rechecks (twice), a touch-only rewrite with identical
-- bytes still passes after the forced rehash, and the pinned-oracle
-- @lib@ symbolic link is accepted as the libdir binding. Negative
-- (-): deleted files, extra tree files, producer sidecar
-- appearing/vanishing, environment and epoch drift, a file swapped
-- for a symbolic link, and same-size libdir @settings@ edits all
-- throw 'IOException'; capture itself refuses a missing boot role
-- and malformed epoch/producer values. Fixtures: one temp directory;
-- no JVM, network, or compiler is invoked.
--
-- Build (coordinator, mirroring the other @native-hs/ghcd@ checks):
--   ghc -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns
--       -Wincomplete-record-updates -Widentities
--       -Wredundant-constraints -Wmissing-export-lists
--       -Wno-name-shadowing -outputdir <obj>
--       -i native-hs/ghcd -i native-hs/mstg
--       --make native-hs/ghcd/PixelEpochCheck.hs -o <bin>
module Main (main) where

import Control.Exception (IOException, finally, try)
import qualified Data.ByteString as B
import PkgCasHash (sha256, toHexLower)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import PixelEpoch (capturePixelEpoch, checkPixelEpoch)
import System.Directory (createDirectory, createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getExecutablePath, lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files (createSymbolicLink)
import System.Posix.Process (getProcessID)

type Counter = IORef (Int, Int)

envVars :: [String]
envVars = ["GHC_JVM_GHC_LIBDIR", "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR", "GHC_JVM_PIXEL_EPOCH"]

check :: Counter -> String -> Bool -> IO ()
check ref name ok = modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1)) >> putStrLn ((if ok then "ok - " else "FAIL - ") ++ name)

saveRestore :: IO a -> IO a
saveRestore run = do
  saved <- zip envVars <$> mapM lookupEnv envVars
  run `finally` mapM_ go saved
  where
    go (name, value) = maybe (unsetEnv name) (setEnv name) value

writeAt :: FilePath -> String -> IO ()
writeAt path contents = createDirectoryIfMissing True (takeDirectory path) >> writeFile path contents

rootOf :: FilePath -> FilePath
rootOf prefix = prefix </> "libexec" </> "ghc-jvm"

mkFixture :: FilePath -> IO FilePath
mkFixture prefix = do
  let root = rootOf prefix
  writeAt (prefix </> "bin" </> "ghc") "ghc\n"
  writeAt (root </> "boot.jar") "boot-jar-v1\n"
  exeHash <- toHexLower . sha256 <$> (getExecutablePath >>= B.readFile)
  bootHash <- toHexLower . sha256 <$> B.readFile (root </> "boot.jar")
  writeAt (root </> "boot.jar.producer-sha256") $
    unlines ["ghc-jvm-link=3", "exe_sha256=" ++ exeHash, "jar_sha256=" ++ bootHash]
  writeAt (root </> "rts-classes" </> "ghcjvm" </> "rts" </> "JarMain.class") "class\n"
  writeAt (root </> "rts-classes" </> "ghcjvm" </> "rts" </> "Other.class") "other\n"
  writeAt (root </> "deps" </> "bcprov-jdk18on-1.83.jar") "bcprov\n"
  writeAt (root </> "nativedir" </> "native.json") "{}\n"
  writeAt (root </> "licenses" </> "LICENSE") "Apache-2.0\n"
  writeAt (root </> "lib" </> "settings") "settings\n"
  writeAt (root </> "lib" </> "package.conf.d" </> "package.cache") "cache\n"
  pure root

setEnvsFor :: FilePath -> IO ()
setEnvsFor root = do
  setEnv "GHC_JVM_GHC_LIBDIR" (root </> "lib")
  setEnv "GHC_JVM_PRODUCTION_BOOT_JAR" (root </> "boot.jar")
  setEnv "GHC_JVM_RTS_CLASSES" (root </> "rts-classes")
  setEnv "GHC_JVM_BCPROV_JAR" (root </> "deps" </> "bcprov-jdk18on-1.83.jar")
  setEnv "GHC_JVM_NATIVE_DIR" (root </> "nativedir")
  setEnv "GHC_JVM_LICENSES_DIR" (root </> "licenses")
  setEnv "GHC_JVM_PIXEL_EPOCH" (replicate 64 'b')

expectOk :: Counter -> String -> IO () -> IO ()
expectOk ref name run = do
  result <- try run :: IO (Either IOException ())
  case result of
    Right () -> check ref name True
    Left err -> check ref (name ++ " (threw: " ++ show err ++ ")") False

expectThrow :: Counter -> String -> IO a -> IO ()
expectThrow ref name run = do
  result <- try (run >> pure ()) :: IO (Either IOException ())
  case result of
    Left err -> check ref name ("pixel-epoch" `isInfixOf` show err)
    Right _ -> check ref name False

fresh :: FilePath -> Int -> IO (FilePath, FilePath)
fresh base idx = do
  let prefix = base </> ("fx" ++ show idx)
  root <- mkFixture prefix
  setEnvsFor root
  pure (prefix, root)

main :: IO ()
main = saveRestore $ do
  ref <- newIORef (0, 0)
  tmp <- getTemporaryDirectory
  pid <- getProcessID
  let base = tmp </> ("pixel-epoch-check-" ++ show pid)
  createDirectory base
  -- Positive: capture and recheck, twice.
  (_, root1) <- fresh base 1
  epoch1 <- capturePixelEpoch
  expectOk ref "positive: capture then check passes" (checkPixelEpoch epoch1)
  expectOk ref "positive: second check passes" (checkPixelEpoch epoch1)
  -- Positive: touch-only rewrite (identical bytes) passes via rehash.
  writeAt (root1 </> "boot.jar") "boot-jar-v1\n"
  expectOk ref "positive: identical rewrite passes" (checkPixelEpoch epoch1)
  -- A syntactically valid but stale producer must fail even on first load.
  (_, staleRoot) <- fresh base 14
  writeAt (staleRoot </> "boot.jar") "boot-jar-v2\n"
  expectThrow ref "negative: stale producer jar digest" capturePixelEpoch
  (_, rootT) <- fresh base 15
  writeAt (rootT </> "boot.jar.producer-sha256") (replicate 64 'a' ++ "\n")
  expectThrow ref "negative: bare digest is not an installed producer" capturePixelEpoch
  -- Positive: pinned-oracle lib symlink as libdir binding.
  (prefixL, rootL) <- fresh base 2
  let extLib = prefixL </> "oracle-lib"
  writeAt (extLib </> "settings") "settings\n"
  writeAt (extLib </> "package.conf.d" </> "package.cache") "cache\n"
  removeDirectoryRecursive (rootL </> "lib")
  createSymbolicLink extLib (rootL </> "lib")
  epochL <- capturePixelEpoch
  expectOk ref "positive: libdir symlink binding passes" (checkPixelEpoch epochL)
  -- Regression: same-size boot jar content edit after capture.
  (_, rootR) <- fresh base 3
  epochR <- capturePixelEpoch
  writeAt (rootR </> "boot.jar") "boot-jar-v2\n"
  expectThrow ref "regression: same-size boot edit refused" (checkPixelEpoch epochR)
  -- Negative: deleted bcprov jar.
  (_, rootD) <- fresh base 4
  epochD <- capturePixelEpoch
  removeFile (rootD </> "deps" </> "bcprov-jdk18on-1.83.jar")
  expectThrow ref "negative: deleted bcprov refused" (checkPixelEpoch epochD)
  -- Negative: extra file in the RTS tree.
  (_, rootX) <- fresh base 5
  epochX <- capturePixelEpoch
  writeAt (rootX </> "rts-classes" </> "ghcjvm" </> "rts" </> "Extra.class") "extra\n"
  expectThrow ref "negative: extra RTS file refused" (checkPixelEpoch epochX)
  -- Negative: producer sidecar vanishes.
  (_, rootV) <- fresh base 6
  epochV <- capturePixelEpoch
  removeFile (rootV </> "boot.jar.producer-sha256")
  expectThrow ref "negative: vanished producer refused" (checkPixelEpoch epochV)
  -- Negative: producer sidecar appears after capture without one.
  (_, rootA) <- fresh base 7
  removeFile (rootA </> "boot.jar.producer-sha256")
  epochA <- capturePixelEpoch
  writeAt (rootA </> "boot.jar.producer-sha256") (replicate 64 'c' ++ "\n")
  expectThrow ref "negative: appeared producer refused" (checkPixelEpoch epochA)
  -- Negative: role environment drift.
  (_, rootE) <- fresh base 8
  epochE <- capturePixelEpoch
  setEnv "GHC_JVM_RTS_CLASSES" (rootE </> "nativedir")
  expectThrow ref "negative: RTS_CLASSES drift refused" (checkPixelEpoch epochE)
  -- Negative: bcprov jar swapped for a symlink to identical bytes.
  (prefixS, rootS) <- fresh base 9
  epochS <- capturePixelEpoch
  writeAt (prefixS </> "copy.jar") "bcprov\n"
  removeFile (rootS </> "deps" </> "bcprov-jdk18on-1.83.jar")
  createSymbolicLink (prefixS </> "copy.jar") (rootS </> "deps" </> "bcprov-jdk18on-1.83.jar")
  expectThrow ref "negative: symlink swap refused" (checkPixelEpoch epochS)
  -- Negative: same-size libdir settings edit.
  (_, rootL2) <- fresh base 10
  epochL2 <- capturePixelEpoch
  writeAt (rootL2 </> "lib" </> "settings") "settingx\n"
  expectThrow ref "negative: settings edit refused" (checkPixelEpoch epochL2)
  -- Negative: broker epoch env drift.
  (_, _root8) <- fresh base 11
  epoch8 <- capturePixelEpoch
  setEnv "GHC_JVM_PIXEL_EPOCH" (replicate 64 'd')
  expectThrow ref "negative: epoch env drift refused" (checkPixelEpoch epoch8)
  -- Negative capture: no role envs at all.
  mapM_ unsetEnv envVars
  expectThrow ref "negative capture: missing boot role refused" capturePixelEpoch
  -- Negative capture: malformed broker epoch.
  (_, _rootM) <- fresh base 12
  setEnv "GHC_JVM_PIXEL_EPOCH" "XYZ"
  expectThrow ref "negative capture: malformed epoch refused" capturePixelEpoch
  -- Negative capture: malformed producer sidecar.
  (_, rootP) <- fresh base 13
  writeAt (rootP </> "boot.jar.producer-sha256") "not-hex\n"
  expectThrow ref "negative capture: malformed producer refused" capturePixelEpoch
  removeDirectoryRecursive base
  (passes, failures) <- readIORef ref
  putStrLn ("PixelEpochCheck: " ++ show passes ++ " passed, " ++ show failures ++ " failed")
  if failures > 0 then exitFailure else pure ()
