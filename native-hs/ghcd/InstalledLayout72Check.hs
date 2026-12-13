-- SPDX-License-Identifier: Apache-2.0
-- | Triad for 'GHC.Driver.InstalledLayout': regression = dev builds (no adjacent libexec/ghc-jvm root, or a non-bin executable) are no-ops (absent root must not throw), and a marker that exists but cannot be inspected (libexec as a regular file, root as a symbolic link) refuses instead of silently taking the dev default; positive (+) = a complete layout binds all six defaults exactly, reports its root, empty counts as unset, explicit values survive, the pinned-oracle @lib@ symbolic link is followed, and invoking through an executable symbolic link canonicalises to the installed prefix; negative (-) = each missing/empty/wrong-kind/symlinked required path (settings, package.conf.d, boot.jar, JarMain, bcprov, native.json, licenses, dangling-symlink root) refuses naming its exact path and mutates nothing. Fixtures: one temp directory.
module Main (main) where

import Control.Exception (finally)
import Control.Monad (when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import GHC.Driver.InstalledLayout (configureInstalledLayout, configureInstalledLayoutAt, configureInstalledLayoutRootAt)
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files (createSymbolicLink)
import System.Posix.Process (getProcessID)

type Counter = IORef (Int, Int)
envVars :: [String]
envVars = ["GHC_JVM_GHC_LIBDIR", "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR"]

check :: Counter -> String -> Bool -> IO ()
check ref name ok = modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1)) >> putStrLn ((if ok then "ok - " else "FAIL - ") ++ name)

clearEnv :: IO ()
clearEnv = mapM_ unsetEnv envVars

restoreEnv :: [(String, Maybe String)] -> IO ()
restoreEnv saved = mapM_ go saved where go (name, value) = maybe (unsetEnv name) (setEnv name) value

saveRestore :: IO a -> IO a
saveRestore run = do
  saved <- zip envVars <$> mapM lookupEnv envVars
  run `finally` restoreEnv saved

writeAt :: FilePath -> String -> IO ()
writeAt path contents = createDirectoryIfMissing True (takeDirectory path) >> writeFile path contents
rootOf :: FilePath -> FilePath
rootOf prefix = prefix </> "libexec" </> "ghc-jvm"

mkLayout :: FilePath -> IO ()
mkLayout prefix = do
  let root = rootOf prefix
  writeAt (prefix </> "bin" </> "ghc") "ghc\n" >> writeAt (root </> "lib" </> "settings") "settings\n" >> writeAt (root </> "lib" </> "package.conf.d" </> "package.cache") "cache\n"
  writeAt (root </> "boot.jar") "boot-jar\n" >> writeAt (root </> "rts-classes" </> "ghcjvm" </> "rts" </> "JarMain.class") "class\n" >> writeAt (root </> "deps" </> "bcprov-jdk18on-1.83.jar") "bcprov\n"
  writeAt (root </> "nativedir" </> "native.json") "{}\n" >> writeAt (root </> "licenses" </> "LICENSE") "Apache-2.0\n"

expected :: FilePath -> [(String, String)]
expected canon = [ ("GHC_JVM_GHC_LIBDIR", rootOf canon </> "lib"), ("GHC_JVM_PRODUCTION_BOOT_JAR", rootOf canon </> "boot.jar"), ("GHC_JVM_RTS_CLASSES", rootOf canon </> "rts-classes"), ("GHC_JVM_BCPROV_JAR", rootOf canon </> "deps" </> "bcprov-jdk18on-1.83.jar"), ("GHC_JVM_NATIVE_DIR", rootOf canon </> "nativedir"), ("GHC_JVM_LICENSES_DIR", rootOf canon </> "licenses") ]

unsetExcept :: [String] -> IO Bool
unsetExcept keep = and <$> mapM keepOne envVars
  where keepOne name = if name `elem` keep then (== Just "/explicit/kept") <$> lookupEnv name else (== Nothing) <$> lookupEnv name

expectNoop :: Counter -> String -> IO (Either String ()) -> IO ()
expectNoop ref name run = clearEnv >> run >>= \result -> unsetExcept [] >>= \unset -> check ref name (result == Right () && unset)

expectRefused :: Counter -> String -> FilePath -> [String] -> IO ()
expectRefused ref name exe needles = do
  clearEnv >> setEnv "GHC_JVM_RTS_CLASSES" "/explicit/kept"
  result <- configureInstalledLayoutAt exe
  kept <- lookupEnv "GHC_JVM_RTS_CLASSES"
  unset <- unsetExcept ["GHC_JVM_RTS_CLASSES"]
  check ref name (either (\msg -> all (\n -> n `isInfixOf` msg) needles) (const False) result && kept == Just "/explicit/kept" && unset)

negatives :: [(String, FilePath -> IO (), String, FilePath)]
negatives =
  [ ("settings missing", \r -> removeFile (r </> "lib" </> "settings"), "GHC_JVM_GHC_LIBDIR", "lib" </> "settings")
  , ("settings empty", \r -> writeAt (r </> "lib" </> "settings") "", "GHC_JVM_GHC_LIBDIR", "lib" </> "settings"), ("package.conf.d missing", \r -> removeDirectoryRecursive (r </> "lib" </> "package.conf.d"), "GHC_JVM_GHC_LIBDIR", "lib" </> "package.conf.d")
  , ("package.conf.d empty", \r -> removeFile (r </> "lib" </> "package.conf.d" </> "package.cache"), "GHC_JVM_GHC_LIBDIR", "lib" </> "package.conf.d"), ("boot jar empty", \r -> writeAt (r </> "boot.jar") "", "GHC_JVM_PRODUCTION_BOOT_JAR", "boot.jar")
  , ("boot jar symlink", \r -> removeFile (r </> "boot.jar") >> createSymbolicLink (r </> "lib" </> "settings") (r </> "boot.jar"), "GHC_JVM_PRODUCTION_BOOT_JAR", "boot.jar"), ("JarMain missing", \r -> removeFile (r </> "rts-classes" </> "ghcjvm" </> "rts" </> "JarMain.class"), "GHC_JVM_RTS_CLASSES", "rts-classes" </> "ghcjvm" </> "rts" </> "JarMain.class")
  , ("bcprov missing", \r -> removeFile (r </> "deps" </> "bcprov-jdk18on-1.83.jar"), "GHC_JVM_BCPROV_JAR", "deps" </> "bcprov-jdk18on-1.83.jar"), ("native.json missing", \r -> removeFile (r </> "nativedir" </> "native.json"), "GHC_JVM_NATIVE_DIR", "nativedir" </> "native.json")
  , ("native.json empty", \r -> writeAt (r </> "nativedir" </> "native.json") "", "GHC_JVM_NATIVE_DIR", "nativedir" </> "native.json"), ("licenses empty", \r -> removeFile (r </> "licenses" </> "LICENSE"), "GHC_JVM_LICENSES_DIR", "licenses")
  , ("root dangling symlink", \r -> removeDirectoryRecursive r >> createSymbolicLink "no-such-target" r, "installed-layout", "") ]

negative :: Counter -> FilePath -> (Int, (String, FilePath -> IO (), String, FilePath)) -> IO ()
negative ref base (index, (name, mutate, envName, rel)) = do
  let prefix = base </> ("neg" ++ show index)
  mkLayout prefix
  canon <- canonicalizePath prefix
  mutate (rootOf prefix)
  expectRefused ref ("negative: " ++ name) (canon </> "bin" </> "ghc") [envName, if null rel then rootOf canon else rootOf canon </> rel]
main :: IO ()
main = saveRestore $ do
  ref <- newIORef (0, 0)
  tmp <- getTemporaryDirectory
  pid <- getProcessID
  let base = tmp </> ("installed-layout72-check-" ++ show pid)
  createDirectory base
  expectNoop ref "dev build via getExecutablePath is a no-op" configureInstalledLayout
  let absent = base </> "absent"
  writeAt (absent </> "bin" </> "ghc") "ghc\n"
  expectNoop ref "absent installation root is a no-op" (configureInstalledLayoutAt (absent </> "bin" </> "ghc"))
  rootAbsent <- configureInstalledLayoutRootAt (absent </> "bin" </> "ghc")
  check ref "absent installation root reports no layout" (rootAbsent == Right Nothing)
  let nonbin = base </> "nonbin"
  mkLayout nonbin >> writeAt (nonbin </> "other" </> "ghc") "ghc\n"
  expectNoop ref "non-bin executable consults no prefix" (configureInstalledLayoutAt (nonbin </> "other" </> "ghc"))
  let full = base </> "full"
  mkLayout full
  canonFull <- canonicalizePath full
  clearEnv >> setEnv "GHC_JVM_GHC_LIBDIR" ""
  resultFull <- configureInstalledLayoutAt (canonFull </> "bin" </> "ghc")
  bound <- mapM (\(n, p) -> (== Just p) <$> lookupEnv n) (expected canonFull)
  check ref "complete layout binds exact defaults (empty = unset)" (resultFull == Right () && and bound)
  rootFull <- configureInstalledLayoutRootAt (canonFull </> "bin" </> "ghc")
  check ref "complete layout reports its root" (rootFull == Right (Just (rootOf canonFull)))
  let explicit = base </> "explicit"
  mkLayout explicit
  canonExp <- canonicalizePath explicit
  clearEnv >> setEnv "GHC_JVM_GHC_LIBDIR" "/explicit/lib" >> setEnv "GHC_JVM_BCPROV_JAR" "/explicit/bc.jar"
  resultExp <- configureInstalledLayoutAt (canonExp </> "bin" </> "ghc")
  vals <- mapM lookupEnv ["GHC_JVM_GHC_LIBDIR", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR"]
  check ref "explicit env preserved, rest defaulted" (resultExp == Right () && vals == [Just "/explicit/lib", Just "/explicit/bc.jar", Just (rootOf canonExp </> "nativedir")])
  let linkedlib = base </> "linkedlib"
      extlib = base </> "oracle-lib"
  mkLayout linkedlib >> writeAt (extlib </> "settings") "settings\n" >> writeAt (extlib </> "package.conf.d" </> "package.cache") "cache\n"
  removeDirectoryRecursive (rootOf linkedlib </> "lib") >> createSymbolicLink extlib (rootOf linkedlib </> "lib")
  canonLinkLib <- canonicalizePath linkedlib
  clearEnv
  resultLinkLib <- configureInstalledLayoutAt (canonLinkLib </> "bin" </> "ghc")
  linkLib <- lookupEnv "GHC_JVM_GHC_LIBDIR"
  check ref "positive: pinned oracle lib symlink followed" (resultLinkLib == Right () && linkLib == Just (rootOf canonLinkLib </> "lib"))
  writeAt (base </> "linkbin" </> "placeholder") "x\n" >> createSymbolicLink (canonFull </> "bin" </> "ghc") (base </> "linkbin" </> "ghc-link")
  clearEnv
  rootExeLink <- configureInstalledLayoutRootAt (base </> "linkbin" </> "ghc-link")
  check ref "positive: executable symlink canonicalises to prefix" (rootExeLink == Right (Just (rootOf canonFull)))
  mapM_ (negative ref base) (zip [1 :: Int ..] negatives)
  let rootfile = base </> "rootfile"
  writeAt (rootfile </> "bin" </> "ghc") "ghc\n" >> writeAt (rootOf rootfile) "not-a-dir\n"
  canonRoot <- canonicalizePath rootfile
  expectRefused ref "negative: root as regular file" (canonRoot </> "bin" </> "ghc") [rootOf canonRoot]
  let badlibexec = base </> "badlibexec"
  writeAt (badlibexec </> "bin" </> "ghc") "ghc\n" >> writeAt (badlibexec </> "libexec") "not-a-dir\n"
  canonBad <- canonicalizePath badlibexec
  expectRefused ref "regression: libexec file is not a dev build" (canonBad </> "bin" </> "ghc") [canonBad </> "libexec"]
  let rootsym = base </> "rootsym"
      rootsymTarget = base </> "rootsym-target"
  mkLayout rootsym >> mkLayout rootsymTarget
  removeDirectoryRecursive (rootOf rootsym) >> createSymbolicLink (rootOf rootsymTarget) (rootOf rootsym)
  canonSym <- canonicalizePath rootsym
  expectRefused ref "negative: root as symlink to a layout" (canonSym </> "bin" </> "ghc") [rootOf canonSym]
  let noghc = base </> "noghc"
  mkLayout noghc
  canonNo <- canonicalizePath noghc
  removeFile (noghc </> "bin" </> "ghc")
  expectRefused ref "negative: missing real bin/ghc" (canonNo </> "bin" </> "ghc") [canonNo </> "bin" </> "ghc"]
  removeDirectoryRecursive base
  (passes, failures) <- readIORef ref
  putStrLn ("InstalledLayout72Check: " ++ show passes ++ " passed, " ++ show failures ++ " failed")
  when (failures > 0) exitFailure
