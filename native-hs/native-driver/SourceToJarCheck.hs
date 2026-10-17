-- SPDX-License-Identifier: Apache-2.0
-- | Focused regression for the three SourceToJar review defects (base
-- only): exclusive staging, boot documents in the compile argv, and
-- the evidence/exec argv split.
--
-- Run from @native-hs/native-driver@ (sandbox resolves relatively):
--
-- > ghc --make SourceToJarCheck.hs -o /tmp/sourceto jarcheck -i. -i../jstg-reader -i../jstg-validate -i../jstg-input -i../installed-resources -i../driver-slice -i../proc-adapter -i../native-pipeline
-- > /tmp/sourceToJarcheck
--
-- What this proves:
--
-- * usage refuses relative source paths, unknown opt levels, and
--   @prune = True@ loudly (pruning stays outstanding, never silently
--   skipped);
-- * the compile evidence argv starts with the java executable exactly
--   once while the supervised exec args exclude it (the supervisor
--   already places the tool after @--@);
-- * validated boot documents precede fresh documents, in order, in
--   the compile argv;
-- * assembly (and only assembly) carries the native-access flag plus
--   the installed @--rts@\/@--dep@\/@--native@\/@--licenses@ trees;
-- * the classpath order is compiler:RTS:Bouncy-Castle;
-- * staging never reuses a pre-existing directory (sentinel intact)
--   and a usage failure creates no outputs.
--
-- The boot++fresh wiring into 'compileCommand' is pinned by the
-- ordering legs above; executing the full pipeline is owed to a Root
-- strict window. Exit non-zero on any unexpected verdict.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- compile plus execution are owed to a Root strict window; no
-- GHC\/java\/build launch happened here.
module Main where

import Control.Exception (bracket)
import Data.List (isInfixOf)
import DriverBinding (readToolRecord)
import InstalledResources (InstalledLayout (..))
import Jstg.Json (JVal (..), parseJson)
import SourceToJar
  ( JarFailure (..)
  , JarRequest (..)
  , StageCommand (..)
  , assembleCommand
  , buildClasspath
  , checkUsage
  , compileCommand
  , freshStageDir
  , runSourceToJar
  )
import SupervisedCapture (CaptureCaps (..))
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , getCurrentDirectory
  , listDirectory
  , removeDirectoryRecursive
  )
import System.FilePath ((</>))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, readFile, stderr, writeFile)

-- | Fixed test schema document (usage legs never parse it).
testSchema :: JVal
testSchema =
  case parseJson "{\"schema\":true}" of
    Right v -> v
    Left _ -> JStr "unreachable-schema"

-- | Well-formed request over caller-supplied absolute paths.
baseReq :: FilePath -> FilePath -> JarRequest
baseReq src out =
  JarRequest
    { jrHome = Nothing
    , jrDigestProvider = Just (\_ -> return (Left "unused"))
    , jrSchema = testSchema
    , jrMaxJstgBytes = 1048576
    , jrSupervisor = "/bin/true"
    , jrTimeoutSecs = 5
    , jrCpuSecs = 5
    , jrCaps = CaptureCaps 4096 4096 4096 4096
    , jrSource = src
    , jrOutput = out
    , jrOpt = "-O0"
    , jrPrune = False
    }

-- | Installed layout with fixed probe paths.
testLayout :: InstalledLayout
testLayout =
  InstalledLayout
    { installHome = "/home"
    , frontendExe = "/home/fe"
    , compilerJar = "/home/c.jar"
    , rtsJar = "/home/r.jar"
    , bcprovJar = "/home/b.jar"
    , rtsClasses = "/home/rts"
    , nativeDir = "/home/native"
    , licensesDir = "/home/lic"
    , validatorSchema = "/home/s"
    , bootlibIndex = "/home/idx"
    , jdkRecord = "/home/jdk"
    , frontendToolsRecord = "/home/tools"
    }

-- | Fixed probe documents: boot first in index order, then fresh.
bootDocs, freshDocs :: [FilePath]
bootDocs = ["/boot/a.jstg.json", "/boot/b.jstg.json"]
freshDocs = ["/fresh/c.jstg.json"]

testCompile :: StageCommand
testCompile = compileCommand "/bin/java" "/cp" "/p/program.jar" (bootDocs ++ freshDocs)

testAssemble :: StageCommand
testAssemble = assembleCommand "/bin/java" testLayout "/p/program.jar" "/p/out.jar"

-- | Earlier list is a subsequence of the later, in order.
orderedIn :: [String] -> [String] -> Bool
orderedIn _ [] = True
orderedIn [] _ = False
orderedIn (e : es) want@(x : xs)
  | e == x = orderedIn es xs
  | otherwise = orderedIn es want

check :: String -> Bool -> IO Int
check name True = putStrLn ("PASS " ++ name) >> return 0
check name False = hPutStrLn stderr ("FAIL " ++ name) >> return 1

pureLegs :: [IO Int]
pureLegs =
  [ check
      "usage rejects relative source"
      (case checkUsage (baseReq "Main.hs" "/abs/out.jar") of
        Left _ -> True
        Right _ -> False)
  , check
      "usage rejects unknown opt"
      (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrOpt = "O2"}) of
        Left _ -> True
        Right _ -> False)
  , check
      "usage refuses prune loudly"
      (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrPrune = True}) of
        Left msg -> "prune" `isInfixOf` msg
        Right _ -> False)
  , check
      "usage accepts a well-formed request"
      (case checkUsage (baseReq "/abs/in.hs" "/abs/out.jar") of
        Left _ -> False
        Right _ -> True)
  , check
      "compile evidence starts with java exactly once; exec args exclude it"
      (scEvidence testCompile == scTool testCompile : scArgs testCompile
        && scTool testCompile == "/bin/java"
        && case scArgs testCompile of
          (first : _) -> first /= "/bin/java"
          [] -> False
        && "--require-entry" `elem` scArgs testCompile)
  , check
      "boot documents precede fresh documents in order"
      (orderedIn (scEvidence testCompile) (bootDocs ++ freshDocs))
  , check
      "assembly carries native access and install trees; compile lacks it"
      ("--enable-native-access=ALL-UNNAMED" `elem` scArgs testAssemble
        && "--enable-native-access=ALL-UNNAMED" `notElem` scArgs testCompile
        && "--rts" `elem` scArgs testAssemble
        && "--dep" `elem` scArgs testAssemble
        && "--native" `elem` scArgs testAssemble
        && "--licenses" `elem` scArgs testAssemble
        && "--out" `elem` scArgs testAssemble)
  , check
      "buildClasspath order is compiler:rts:bcprov"
      (buildClasspath testLayout == "/home/c.jar:/home/r.jar:/home/b.jar")
  ]

-- | Staging never reuses a pre-existing directory: the sentinel
-- survives, the fresh directory differs, and only owned directories
-- are removed by this leg.
stagingLeg :: FilePath -> IO Int
stagingLeg sandbox = do
  let base = sandbox </> "probe.jar"
      taken = base ++ ".stage"
  createDirectory taken
  writeFile (taken </> "sentinel") "untouchable"
  fresh <- freshStageDir base
  case fresh of
    Left why -> do
      hPutStrLn stderr ("FAIL staging exclusivity refused: " ++ why)
      return 1
    Right dir -> do
      sentinel <- readFile (taken </> "sentinel")
      removeDirectoryRecursive dir
      removeDirectoryRecursive taken
      check
        "staging never reuses an existing directory"
        (dir /= taken && sentinel == "untouchable")

-- | A usage failure creates no outputs: the full entry refuses before
-- discovery, staging, or any spawn.
noOutputLeg :: FilePath -> IO Int
noOutputLeg sandbox = do
  let req = (baseReq (sandbox </> "Main.hs") (sandbox </> "o.jar")) {jrOpt = "bogus"}
  outcome <- runSourceToJar req
  entries <- listDirectory sandbox
  check
    "usage failure creates no outputs"
    (case outcome of
      Left (JarUsage _) -> not (any (".stage" `isInfixOf`) entries)
      _ -> False)

-- | Installed tool records resolve exactly one absolute path line and
-- refuse missing, relative, blank, or multi-line records loudly
-- (no PATH search, no guessing; interior spaces are preserved).
recordLegs :: FilePath -> IO Int
recordLegs sandbox = do
  let home = sandbox </> "home"
      recordDir = home </> "libexec/ghc-jvm"
  createDirectoryIfMissing True recordDir
  writeFile (recordDir </> "good.txt") "/abs/sup\n"
  writeFile (recordDir </> "spaced.txt") "/abs/with space/sup\n"
  writeFile (recordDir </> "relative.txt") "rel/sup\n"
  writeFile (recordDir </> "blank.txt") "\n   \n"
  writeFile (recordDir </> "multi.txt") "/abs/a\n/abs/b\n"
  good <- readToolRecord home "good.txt"
  spaced <- readToolRecord home "spaced.txt"
  missing <- readToolRecord home "absent.txt"
  relative <- readToolRecord home "relative.txt"
  blank <- readToolRecord home "blank.txt"
  multi <- readToolRecord home "multi.txt"
  first <- check "tool record resolves absolute path" (good == Right "/abs/sup")
  second <- check "tool record preserves interior spaces" (spaced == Right "/abs/with space/sup")
  third <- check "missing record refuses" (isRefusal missing)
  fourth <- check "relative record refuses" (isRefusal relative)
  fifth <- check "blank record refuses" (isRefusal blank)
  sixth <- check "multi-line record refuses" (isRefusal multi)
  return (first + second + third + fourth + fifth + sixth)
  where
    isRefusal :: Either String FilePath -> Bool
    isRefusal (Left _) = True
    isRefusal (Right _) = False

main :: IO ()
main = do
  cwd <- getCurrentDirectory
  let sandbox = cwd </> "jar-check-sandbox"
  fails <-
    bracket
      (createDirectoryIfMissing True sandbox >> return sandbox)
      (\root -> removeDirectoryRecursive root)
      (\root -> do
        own <- sequence (pureLegs ++ [stagingLeg root, noOutputLeg root, recordLegs root])
        return (sum own))
  if fails /= 0
    then do
      hPutStrLn stderr (show fails ++ " source-to-jar check(s) failed")
      exitFailure
    else putStrLn "SourceToJarCheck: all checks passed"
