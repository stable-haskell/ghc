-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused ownership/canonicalization/staging checks for the
-- per-stage sandbox policy IO. No child process is started here:
-- every launch-shaped refusal is asserted as a value, and the only
-- filesystem effects are owned temp directories created and removed
-- by the check itself.
module Main (main) where

import CompilerPolicy (StageInputs (..))
import Control.Exception (IOException, bracket, onException, try)
import Data.Bits ((.&.))
import InstalledResources
  ( BootDoc (..)
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , JavaBinding (..)
  )
import StagePolicyIO
  ( canonicalStagePaths
  , makePolicyDir
  , resolveExecTarget
  , stagePolicyEnv
  , toolPathVar
  , validateWritableRoots
  , withFreshPolicyRoot
  , withStagedPolicy
  , wrapRequestArgv
  )
import System.Directory
  ( canonicalizePath
  , createDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath (takeFileName, (</>))
import System.IO (hClose, hPutStrLn, openTempFile, stderr, withFile, IOMode (ReadMode), hGetContents)
import System.Posix.Files
  ( FileStatus
  , createSymbolicLink
  , fileMode
  , fileOwner
  , getSymbolicLinkStatus
  , isDirectory
  , setFileMode
  )
import System.Posix.User (getEffectiveUserID)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, openFd)

check :: String -> Bool -> IO Bool
check label ok = do
  hPutStrLn stderr ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

withOwnedScratch :: (FilePath -> IO a) -> IO a
withOwnedScratch = bracket acquire removeDirectoryRecursive
  where
    acquire = do
      tmp <- getTemporaryDirectory
      (marker, handle) <- openTempFile tmp "stage-policy-io-check-"
      hClose handle `onException` removeFile marker
      let scratch = marker ++ ".dir"
      createDirectory scratch `onException` removeFile marker
      removeFile marker `onException` removeDirectoryRecursive scratch
      setFileMode scratch 0o700 `onException` removeDirectoryRecursive scratch
      canonicalizePath scratch

withPrivateDirectory :: FilePath -> String -> (FilePath -> IO a) -> IO a
withPrivateDirectory root name use = do
  let path = root </> name
  createDirectory path
  setFileMode path 0o700
  canonical <- canonicalizePath path
  use canonical

touchFile :: FilePath -> IO FilePath
touchFile path = do
  fd <- openFd path WriteOnly (defaultFileFlags { creat = Just 0o644 })
  closeFd fd
  canonicalizePath path

modeOf :: FilePath -> IO Int
modeOf path = do
  st <- getSymbolicLinkStatus path
  pure (fromIntegral (fileMode st) :: Int)

-- Note [Total Fixture Paths]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Fixture paths are built by direct total binds, never by partial
-- list indexing: an indexing operator would throw on a short list
-- instead of failing the check loudly.
fakeResources :: FilePath -> [FilePath] -> [FilePath] -> IO DiscoveredResources
fakeResources root toolDirs docFiles = do
  frontend <- touchFile (root </> "frontend")
  -- See Note [Total Fixture Paths].
  compilerJarPath <- touchFile (root </> "compiler.jar")
  rtsJarPath <- touchFile (root </> "rts.jar")
  bcprovJarPath <- touchFile (root </> "bcprov.jar")
  -- The RTS classes, native, and licenses trees below are
  -- caller-provided owned 0700 directories, set up once per
  -- scratch root: stagePolicyEnv grants them with existence
  -- stats, but creating them here would throw EEXIST on the
  -- second fakeResources call against the same root.
  let layout = InstalledLayout
        { installHome = root
        , frontendExe = frontend
        , compilerJar = compilerJarPath
        , rtsJar = rtsJarPath
        , bcprovJar = bcprovJarPath
        , validatorJar = root </> "validator.jar"
        , rtsClasses = root </> "rts"
        , nativeDir = root </> "native"
        , licensesDir = root </> "licenses"
        , validatorSchema = root </> "schema.json"
        , bootlibIndex = root </> "bootlib.index.json"
        , jdkRecord = root </> "jdk-home.txt"
        , frontendToolsRecord = root </> "frontend-tools-path.txt"
        , toolRuntimeRootsRecord = root </> "tool-runtime-read-roots.txt"
        , toolRuntimeSeedsRecord = root </> "tool-runtime-read-seeds.txt"
        , frontendProducerSeedsRecord = root </> "frontend-producer-seeds.txt"
        }
  pure DiscoveredResources
    { discoveredLayout = layout
    , discoveredJava = SearchPathJava
    , frontendToolsDirs = toolDirs
    , bootDocs = [BootDoc doc "0" | doc <- docFiles]
    , digestRequests = []
    , pendingChecks = []
    , toolRuntimeRoots = []
    , toolRuntimeSeeds = []
    , frontendProducerSeeds = []
    }

validInputs :: FilePath -> FilePath -> StageInputs
validInputs readable writable = StageInputs
  { readablePaths = [readable]
  , writableRoots = [writable]
  , allowedExecs = ["/usr/bin/env", "/usr/bin/sandbox-exec"]
  , pinnedEnv =
      [ ("PATH", "/usr/bin:/bin")
      , ("LC_ALL", "C")
      , ("TMPDIR", writable)
      ]
  }

main :: IO ()
main = withOwnedScratch $ \root -> do
  readable <- withPrivateDirectory root "readable" pure
  writable <- withPrivateDirectory root "writable" pure
  toolDir <- withPrivateDirectory root "tools" pure
  docFile <- touchFile (root </> "doc.jstg.json")
  -- Owned install-tree fixtures for the stage env, set up once:
  -- fakeResources is called twice on this root below, and an
  -- exclusive create per call would throw EEXIST on the second.
  _ <- withPrivateDirectory root "rts" pure
  _ <- withPrivateDirectory root "native" pure
  _ <- withPrivateDirectory root "licenses" pure

  canonicalOk <- canonicalStagePaths [readable]
  linkMissing <- try (createSymbolicLink readable (root </> "read-link")) :: IO (Either IOException ())
  aliasRefused <- case linkMissing of
    Left _ -> pure False
    Right () -> isLeft <$> canonicalStagePaths [root </> "read-link"]
  relativeRefused <- isLeft <$> canonicalStagePaths ["relative/path"]
  nulRefused <- isLeft <$> canonicalStagePaths ["/tmp/\0evil"]
  missingRefused <- isLeft <$> canonicalStagePaths [root </> "does-not-exist"]

  writableOk <- validateWritableRoots [writable]
  setFileMode writable 0o755
  modeRefused <- isLeft <$> validateWritableRoots [writable]
  setFileMode writable 0o700
  plainFile <- touchFile (root </> "plain")
  fileRefused <- isLeft <$> validateWritableRoots [plainFile]
  missingRootRefuses <- isLeft <$> validateWritableRoots [root </> "no-such-root"]

  execMissing <- isLeft <$> resolveExecTarget (root </> "no-such-tool")
  execDirRefused <- isLeft <$> resolveExecTarget readable
  execPlain <- isLeft <$> resolveExecTarget plainFile
  execEnv <- resolveExecTarget "/usr/bin/env"

  resources <- fakeResources root [toolDir] [docFile]
  staged <- stagePolicyEnv resources
  let pinnedIsRecorded = case staged of
        Right (_, pathVar) -> pathVar == toolPathVar [toolDir]
        Left _ -> False
      readsCoverAll = case staged of
        Right (readPaths, _) -> all (`elem` readPaths) [toolDir, docFile]
        Left _ -> False
  emptyTools <- fakeResources root [] [docFile] >>= stagePolicyEnv
  let emptyToolsRefuses = isLeft emptyTools

  oldPath <- lookupEnv "PATH"
  setEnv "PATH" "/nonexistent-ambient-xyz"
  stagedAmbient <- stagePolicyEnv resources
  case oldPath of
    Just value -> setEnv "PATH" value
    Nothing -> unsetEnv "PATH"
  let ambientIgnored = case (staged, stagedAmbient) of
        (Right (_, a), Right (_, b)) -> a == b && a == toolPathVar [toolDir]
        _ -> False

  policyDir <- withPrivateDirectory root "policydir" pure
  stagedHappy <- withStagedPolicy policyDir (validInputs readable writable) $ \(eff, profile) -> do
    bytes <- withFile profile ReadMode $ \h -> do
      contents <- hGetContents h
      length contents `seq` pure contents
    names <- listDirectory policyDir
    -- The renderer leads with the version line, then the default
    -- deny: assert both in order, not a deny-prefix that never
    -- matches the actual first line.
    pure (profile, eff, take 2 (lines bytes) == ["(version 1)", "(deny default)"], names)
  let happyOk = case stagedHappy of
        Right (profile, eff, hasDeny, names) ->
          hasDeny && names == [takeFileName profile] && readable `elem` readablePaths eff
        Left _ -> False
  profileGone <- null <$> listDirectory policyDir

  -- Executable aliases are invocation names as well as paths to bound
  -- objects. Preserve the alias in argv and grant both exact spellings.
  aliasTarget <- touchFile (root </> "alias-target")
  setFileMode aliasTarget 0o700
  let execAlias = root </> "alias-tool"
  aliasCreated <- try (createSymbolicLink aliasTarget execAlias) :: IO (Either IOException ())
  aliasTargetResolved <- resolveExecTarget execAlias
  aliasStage <- case (aliasCreated, aliasTargetResolved) of
    (Right (), Right target) -> withStagedPolicy policyDir
      ((validInputs readable writable)
        { allowedExecs = [execAlias, "/usr/bin/env", "/usr/bin/sandbox-exec"] })
      (\(eff, profile) -> do
        let grantsBoth = all (\path -> path `elem` allowedExecs eff
                    && path `elem` readablePaths eff) [execAlias, target]
            wrapped = wrapRequestArgv eff profile [execAlias, "--alias-probe"]
            argvKeepsAlias = case wrapped of
              Right actual -> endsWith [execAlias, "--alias-probe"] actual
              Left _ -> False
        pure (grantsBoth, argvKeepsAlias))
    _ -> pure (Left "could not create or resolve executable alias")
  let (aliasGrantsBoth, aliasArgvKeepsName) = case aliasStage of
        Right pair -> pair
        _ -> (False, False)

  -- Refuse aliases whose physical parent or resolved target is child-writable.
  let writableParentAlias = writable </> "alias-tool"
  writableParentCreated <- try (createSymbolicLink aliasTarget writableParentAlias)
    :: IO (Either IOException ())
  writableParentRefuses <- case writableParentCreated of
    Left _ -> pure False
    Right () -> isLeft <$> withStagedPolicy policyDir
      ((validInputs readable writable)
        { allowedExecs = [writableParentAlias, "/usr/bin/env", "/usr/bin/sandbox-exec"] })
      (\_ -> pure ())

  let parentLinkAlias = root </> "writable-parent-link"
      aliasUnderWritableParent = parentLinkAlias </> "physical-parent-alias-tool"
  parentLinkCreated <- try (createSymbolicLink writable parentLinkAlias)
    :: IO (Either IOException ())
  aliasUnderParentCreated <- try (createSymbolicLink aliasTarget aliasUnderWritableParent)
    :: IO (Either IOException ())
  physicalParentRefuses <- case (parentLinkCreated, aliasUnderParentCreated) of
    (Right (), Right ()) -> isLeft <$> withStagedPolicy policyDir
      ((validInputs readable writable)
        { allowedExecs = [aliasUnderWritableParent, "/usr/bin/env", "/usr/bin/sandbox-exec"] })
      (\_ -> pure ())
    _ -> pure False

  targetInWritable <- touchFile (writable </> "target-tool")
  setFileMode targetInWritable 0o700
  let aliasToWritableTarget = root </> "alias-to-writable-target"
  writableTargetCreated <- try (createSymbolicLink targetInWritable aliasToWritableTarget)
    :: IO (Either IOException ())
  writableTargetRefuses <- case writableTargetCreated of
    Left _ -> pure False
    Right () -> isLeft <$> withStagedPolicy policyDir
      ((validInputs readable writable)
        { allowedExecs = [aliasToWritableTarget, "/usr/bin/env", "/usr/bin/sandbox-exec"] })
      (\_ -> pure ())

  aliasOutside <- withPrivateDirectory root "alias-outside" pure
  let writableParentLink = writable </> "parent-link"
      aliasThroughWritablePath = writableParentLink </> "alias-tool"
  writableParentLinkCreated <- try (createSymbolicLink aliasOutside writableParentLink)
    :: IO (Either IOException ())
  aliasThroughWritableCreated <- try (createSymbolicLink aliasTarget aliasThroughWritablePath)
    :: IO (Either IOException ())
  writableAliasPathRefuses <- case (writableParentLinkCreated, aliasThroughWritableCreated) of
    (Right (), Right ()) -> isLeft <$> withStagedPolicy policyDir
      ((validInputs readable writable)
        { allowedExecs = [aliasThroughWritablePath, "/usr/bin/env", "/usr/bin/sandbox-exec"] })
      (\_ -> pure ())
    _ -> pure False

  replacementTarget <- touchFile (root </> "replacement-target")
  setFileMode replacementTarget 0o700
  let mutableAlias = root </> "mutable-alias"
  mutableAliasCreated <- try (createSymbolicLink aliasTarget mutableAlias)
    :: IO (Either IOException ())
  retargetRefuses <- case mutableAliasCreated of
    Left _ -> pure False
    Right () -> isLeft <$> withStagedPolicy policyDir
      ((validInputs readable writable)
        { allowedExecs = [mutableAlias, "/usr/bin/env", "/usr/bin/sandbox-exec"] })
      (\_ -> do
        removeFile mutableAlias
        createSymbolicLink replacementTarget mutableAlias)

  innerDir <- withPrivateDirectory root "inner" pure
  policyInWritable <- withStagedPolicy innerDir
    ((validInputs readable innerDir) { writableRoots = [root, innerDir] }) (\_ -> pure ())
  let nestedPolicyRefuses = isLeft policyInWritable

  freshSeen <- withFreshPolicyRoot root "digest" $ \dir -> do
    mode <- modeOf dir
    owner <- getEffectiveUserID
    st <- getSymbolicLinkStatus dir
    pure (mode .&. 0o7777 == 0o700 && fileOwner st == owner, dir)
  let (freshOk, freshDir) = case freshSeen of
        Right pair -> pair
        Left _ -> (False, "")
  freshGone <- try (getSymbolicLinkStatus freshDir) :: IO (Either IOException FileStatus)
  let freshRemoved = isLeft freshGone

  madeOnce <- makePolicyDir (root </> "once-policy")
  madeTwice <- makePolicyDir (root </> "once-policy")
  let exclusiveWins = (not (isLeft madeOnce)) && isLeft madeTwice

  -- A refused create on a preexisting directory must leave it
  -- intact: the EEXIST loser names someone else's path, and the old
  -- ownership-guessing cleanup deleted it.
  victim <- withPrivateDirectory root "victim" pure
  writeFile (victim </> "sentinel") "untouched\n"
  refusedVictim <- makePolicyDir victim
  sentinelKept <- try (readFile (victim </> "sentinel")) :: IO (Either IOException String)
  victimThere <- try (getSymbolicLinkStatus victim) :: IO (Either IOException FileStatus)
  neighbor <- makePolicyDir (root </> "neighbor-policy")
  neighborThere <- case neighbor of
    Left _ -> pure False
    Right fresh -> do
      st <- try (getSymbolicLinkStatus fresh) :: IO (Either IOException FileStatus)
      case st of
        Left _ -> pure False
        Right _ -> do
          _ <- try (removeDirectoryRecursive fresh) :: IO (Either IOException ())
          gone <- try (getSymbolicLinkStatus fresh) :: IO (Either IOException FileStatus)
          pure (isLeft gone)
  let refusedLeavesVictim = isLeft refusedVictim
        && sentinelKept == Right "untouched\n"
        && (case victimThere of { Right st -> isDirectory st; Left _ -> False })
        && neighborThere

  _ <- touchFile (policyDir </> "preexisting")
  nonEmptyRefuses <- isLeft <$> withStagedPolicy policyDir (validInputs readable writable) (\_ -> pure ())
  removeFile (policyDir </> "preexisting")

  execResolved <- mapM resolveExecTarget ["/usr/bin/env", "/usr/bin/sandbox-exec"]
  let execGrantsLoad = case (sequence execResolved, stagedHappy) of
        (Right targets, Right (_, eff, _, _)) ->
          all (`elem` readablePaths eff) targets
        _ -> False
  if happyOk && execGrantsLoad
    then pure ()
    else case stagedHappy of
      Left why -> hPutStrLn stderr ("StagePolicyIOCheck: happy staging refused: " ++ why)
      Right (profile, eff, hasDeny, names) ->
        hPutStrLn stderr
          ("StagePolicyIOCheck: happy staging detail: profile=" ++ profile
            ++ "; deny-prefix=" ++ show hasDeny
            ++ "; entries=" ++ show names
            ++ "; effective-readable=" ++ show (readablePaths eff)
            ++ "; resolved-executables=" ++ show execResolved)

  sequentialReuse <- do
    first <- withFreshPolicyRoot root "reuse" pure
    second <- withFreshPolicyRoot root "reuse" pure
    pure (not (isLeft first) && not (isLeft second))

  looseParent <- withPrivateDirectory root "looseparent" pure
  setFileMode looseParent 0o777
  looseRefuses <- isLeft <$> withFreshPolicyRoot looseParent "digest" (\_ -> pure ())
  setFileMode looseParent 0o700

  parentLink <- try (createSymbolicLink readable (root </> "parent-link")) :: IO (Either IOException ())
  aliasParentOk <- case parentLink of
    Left _ -> pure False
    Right () -> do
      rooted <- withFreshPolicyRoot (root </> "parent-link") "alias" $ \dir -> do
        contents <- listDirectory dir
        pure (null contents)
      pure (rooted == Right True)

  outcomes <- mapM (uncurry check)
    [ ("canonical existing data path stages", canonicalOk == Right [readable])
    , ("symlink alias data path refuses", aliasRefused)
    , ("relative, NUL, and missing data paths refuse", relativeRefused && nulRefused && missingRefused)
    , ("owned 0700 root validates", writableOk == Right ())
    , ("loose-mode, file, and missing roots refuse", modeRefused && fileRefused && missingRootRefuses)
    , ("missing and non-executable tools refuse; system env resolves", execMissing && execPlain && (not (isLeft execEnv)))
    , ("searchable directories refuse as executables", execDirRefused)
    , ("stage env pins PATH to recorded tool dirs, covering jars and docs", pinnedIsRecorded && readsCoverAll)
    , ("empty frontend-tools record refuses", emptyToolsRefuses)
    , ("ambient PATH never reaches the pinned child env", ambientIgnored)
    , ("happy staging hands effective inputs and a deny-led profile", happyOk)
    , ("staged profile is removed by inode cleanup", profileGone && happyOk)
    , ("executable alias and target both receive exact read/exec grants", aliasGrantsBoth)
    , ("wrapped argv preserves the original executable alias", aliasArgvKeepsName)
    , ("executable alias path, parent, or target under writable roots refuses",
         writableParentRefuses && writableTargetRefuses && writableAliasPathRefuses
           && physicalParentRefuses)
    , ("alias retarget during callback refuses the staged operation", retargetRefuses)
    , ("policy directory inside a writable root refuses", nestedPolicyRefuses)
    , ("fresh policy root is owned 0700 and removed afterwards", freshOk && freshRemoved)
    , ("policy directory creation is exclusive", exclusiveWins)
    , ("refused create leaves the preexisting directory and sentinel intact", refusedLeavesVictim)
    , ("non-empty policy directory refuses staging", nonEmptyRefuses)
    , ("granted executables join the readable set as literals", execGrantsLoad)
    , ("fresh policy root name is reusable after cleanup", sequentialReuse)
    , ("world-writable non-sticky parent refuses", looseRefuses)
    , ("aliased system-temp-style parent resolves instead of refusing", aliasParentOk)
    ]
  if and outcomes
    then hPutStrLn stderr ("StagePolicyIOCheck: " ++ show (length outcomes) ++ " checks passed")
    else exitFailure

endsWith :: Eq a => [a] -> [a] -> Bool
endsWith suffix values =
  let start = length values - length suffix
  in start >= 0 && drop start values == suffix
