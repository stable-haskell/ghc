-- SPDX-License-Identifier: Apache-2.0
-- | REAL production 'ProjectedOps' binding for the projected-seed executor.
--
-- This module binds every effect 'InstalledResources.executeProjectedBuild'
-- may perform to real filesystem operations plus the supervised
-- pinned-tool recache through the 'ProcAdapter' seam. It switches no
-- producer record and touches no call site, CLI surface, installer, or
-- Makefile: the executor keeps consuming 'ProjectedOps' exactly as
-- before, and this binding is only selected where the integrator wires
-- it. The projected route itself stays FUTURE ROUTE, NOT WIRED, NO
-- EQUIVALENCE CLAIMED: nothing here proves the projected closure
-- equivalent to the oracle store closure.
--
-- Import discipline (build closure base\/directory\/filepath\/unix with
-- @-i installed-resources+driver@): this module imports NOTHING
-- else, in particular no SupervisedCapture, Capture, BoundedInput,
-- Jstg, DriverBinding, or System.Process.
--
-- RECIPE ASSUMPTION (EXPLICIT, HEAVY-DIFFERENTIAL OWED): the
-- @package.conf.d@ package-database subdir plus the
-- @--global-package-db=\<db\> recache@ argv below is the conventional
-- pinned-profile layout, NOT a verified per-artifact fact. The heavy
-- differential must confirm the subdir name and argv against a real
-- oracle with a real supervisor and real ghc-pkg before any
-- production run. A wrong recipe fails closed here (missing dir, no
-- @.conf@ files, non-'ProcOk', missing @package.cache@), but that
-- failure is still open verification debt, not coverage.
module ProjectedProductionOps
  ( ProductionProjectedConfig (..)
  , mkProductionProjectedConfig
  , productionProjectedOps
  ) where

import Control.Exception (IOException, evaluate, onException, throwIO, try)
import Control.Monad (unless)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, isSuffixOf)
import InstalledResources
  ( DigestProvider, ProjectedOps (..), ProjectedRecacheReceipt (..)
  , ProjectedRecacheRequest (..), RefusalCode (..), ResourceRefusal (..) )
import ProcAdapter
  ( ProcOutcome (..), SupervisedRequest (..), cancelGraceSecs
  , maxAdapterSecs, maxCpuSecs, maxTimeoutSecs, minAdapterSecs
  , runSupervised )
import System.Directory
  ( canonicalizePath, copyFile, createDirectory, createDirectoryIfMissing
  , createDirectoryLink, doesDirectoryExist, doesFileExist
  , getDirectoryContents, getFileSize, removeDirectoryRecursive )
import System.FilePath
  ( (</>), isAbsolute, normalise, takeDirectory, takeFileName )
import System.IO (IOMode (ReadMode), hGetContents, hSetEncoding, utf8, withFile)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Files
  ( FileStatus, fileAccess, getSymbolicLinkStatus, isSymbolicLink, setFileMode )
import System.Posix.Process (getProcessID)

-- | Production binding inputs: the frozen-protocol supervisor binary,
-- the directory staging areas are minted under, and the supervisor
-- wall-clock and CPU limits. Only 'mkProductionProjectedConfig'
-- builds this value, and it stores canonical paths.
data ProductionProjectedConfig = ProductionProjectedConfig
  { supervisor :: FilePath
  , workRoot :: FilePath
  , timeoutSecs :: Double
  , cpuSecs :: Double }
  deriving (Eq, Show)

-- | Fail-closed validated constructor: the supervisor must be absolute
-- and canonical with the readable\/executable bits set (probed with
-- 'fileAccess', mirroring the 'ProcAdapter' pre-flight; symlinks are
-- resolved and the canonical path is stored), the work root must be
-- an existing directory (canonicalized and stored), and the timeout
-- and CPU limits must sit inside the 'ProcAdapter' bounds (including
-- the subsecond-CPU refusal, which would silently disable the limit).
-- The derived adapter bound (timeout past the cancel grace plus a
-- margin) must also fit its cap, so a near-cap timeout refuses here
-- instead of degrading into an adapter cancel at run time.
mkProductionProjectedConfig :: FilePath -> FilePath -> Double -> Double
  -> IO (Either ResourceRefusal ProductionProjectedConfig)
mkProductionProjectedConfig rawSupervisor rawWorkRoot timeout cpu = do
  case do
    checkPathShape "production-supervisor" rawSupervisor
    checkCanonicalAbsolute "production-supervisor" rawSupervisor
    checkPathShape "production-work-root" rawWorkRoot
    checkCanonicalAbsolute "production-work-root" rawWorkRoot
    checkTimeout timeout
    checkCpu cpu
    checkAdapter timeout of
    Left refusal -> pure (Left refusal)
    Right () -> do
      supOutcome <- try (canonicalizePath rawSupervisor)
        :: IO (Either IOException FilePath)
      case supOutcome of
        Left err -> pure (Left (ioRefusal rawSupervisor err))
        Right sup -> do
          workOutcome <- try (canonicalizePath rawWorkRoot)
            :: IO (Either IOException FilePath)
          case workOutcome of
            Left err -> pure (Left (ioRefusal rawWorkRoot err))
            Right work -> do
              isDir <- doesDirectoryExist work
              if not isDir
                then pure (Left (ResourceRefusal MissingResource work
                  "production work root is missing or not a directory; refusing"))
                else do
                  accessOutcome <- try (fileAccess sup True False True)
                    :: IO (Either IOException Bool)
                  case accessOutcome of
                    Left err -> pure (Left (ioRefusal sup err))
                    Right executable ->
                      if not executable
                        then pure (Left (ResourceRefusal UnreadableResource sup
                          "production supervisor is not readable/executable; refusing"))
                        else pure (Right (ProductionProjectedConfig sup work timeout cpu))

checkPathShape :: FilePath -> FilePath -> Either ResourceRefusal ()
checkPathShape record path
  | null path || '\0' `elem` path = Left (ResourceRefusal InvalidResourcePath path
      (record ++ ": empty path or NUL in production path; refusing"))
  | otherwise = Right ()

checkCanonicalAbsolute :: FilePath -> FilePath -> Either ResourceRefusal ()
checkCanonicalAbsolute record path
  | isAbsolute path && normalise path == path = Right ()
  | otherwise = Left (ResourceRefusal MalformedResource path
      (record ++ " must be canonical absolute; refusing"))

checkTimeout :: Double -> Either ResourceRefusal ()
checkTimeout t
  | isNaN t || isInfinite t = Left (ResourceRefusal MalformedResource
      "production-timeout-secs" "production timeout must be finite seconds; refusing")
  | t <= 0 = Left (ResourceRefusal MalformedResource
      "production-timeout-secs" "production timeout must be positive seconds; refusing")
  | t > maxTimeoutSecs = Left (ResourceRefusal MalformedResource
      "production-timeout-secs" "production timeout exceeds the adapter cap; refusing")
  | otherwise = Right ()

checkCpu :: Double -> Either ResourceRefusal ()
checkCpu c
  | isNaN c || isInfinite c = Left (ResourceRefusal MalformedResource
      "production-cpu-secs" "production CPU limit must be finite seconds; refusing")
  | c < 0 = Left (ResourceRefusal MalformedResource
      "production-cpu-secs" "production CPU limit must be non-negative seconds; refusing")
  | c > maxCpuSecs = Left (ResourceRefusal MalformedResource
      "production-cpu-secs" "production CPU limit exceeds the adapter cap; refusing")
  | c > 0 && c < 1 = Left (ResourceRefusal MalformedResource
      "production-cpu-secs" "production CPU limit below 1s would silently disable the limit; refusing")
  | otherwise = Right ()

-- | Adapter bound: the supervisor timeout plus the cancel grace plus a
-- margin, so a supervised recache that needs its full timeout still
-- reports the supervisor's own verdict instead of our cancel.
productionAdapterSecs :: ProductionProjectedConfig -> Double
productionAdapterSecs cfg = timeoutSecs cfg + cancelGraceSecs + 1

checkAdapter :: Double -> Either ResourceRefusal ()
checkAdapter t
  | adapter < minAdapterSecs = Left (ResourceRefusal MalformedResource
      "production-adapter-secs" "derived adapter bound below the 1s floor; refusing")
  | adapter > maxAdapterSecs = Left (ResourceRefusal MalformedResource
      "production-adapter-secs" "derived adapter bound exceeds the cap; refusing")
  | otherwise = Right ()
  where
    adapter = t + cancelGraceSecs + 1

-- | REAL effect binding: every source-taking op canonicalizes
-- (resolving symlinks) and requires containment under the
-- caller-supplied allowed roots plus the IORef-tracked minted staging
-- set; every dest-taking op requires an absolute canonical dest and
-- refuses any symlink form (broken links included); the recache
-- runner goes through 'runSupervised' with the pinned tool. No
-- ambient lookup is consulted anywhere: hashing observations arrive
-- through the caller-supplied provider.
productionProjectedOps :: ProductionProjectedConfig -> [FilePath] -> DigestProvider
  -> IO ProjectedOps
productionProjectedOps cfg allowedRoots provider = do
  canonRoots <- canonicalizeRoots allowedRoots
  mintedRef <- newIORef []
  counterRef <- newIORef (0 :: Int)
  pid <- getProcessID
  let pidTag = show pid
      adapter = productionAdapterSecs cfg
  pure ProjectedOps
    { opsRehash = productionRehash canonRoots mintedRef provider
    , opsReadText = productionRead canonRoots mintedRef
    , opsWriteText = productionWrite
    , opsCopyFile = productionCopy canonRoots mintedRef
    , opsFileSize = productionSize canonRoots mintedRef
    , opsExists = productionExists
    , opsStage = productionStage (workRoot cfg) mintedRef counterRef pidTag
    , opsPublish = productionPublish mintedRef
    , opsCleanup = productionCleanup
    , opsRecache = productionRecache (supervisor cfg) (timeoutSecs cfg)
        (cpuSecs cfg) adapter provider mintedRef
    }

-- | Established roots only: relative roots are dropped (resolving
-- them against the process cwd could grant unintended containment)
-- and unresolvable roots are dropped; both drops fail closed because
-- fewer roots only ever refuse more.
canonicalizeRoots :: [FilePath] -> IO [FilePath]
canonicalizeRoots roots = do
  outcomes <- mapM canonicalizeOne
    [r | r <- roots, not (null r), '\0' `notElem` r, isAbsolute r]
  -- "/" is dropped: it contains every path, and fewer roots refuse more (fail-closed).
  pure [c | Right c <- outcomes, c /= "/"]
  where
    canonicalizeOne :: FilePath -> IO (Either IOException FilePath)
    canonicalizeOne = try . canonicalizePath

ioRefusal :: FilePath -> IOException -> ResourceRefusal
ioRefusal path err
  | isDoesNotExistError err = ResourceRefusal MissingResource path
      ("missing path: " ++ show err)
  | otherwise = ResourceRefusal UnreadableResource path (show err)

-- B3: range dispatch instead of an 'elem' scan over the hex
-- spelling per digest character. See Note [B3 Native Driver Remaining Perf].
isShaHex :: String -> Bool
isShaHex text = length text == 64 && all isHexLower text
  where
    isHexLower c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

strictReadFile :: FilePath -> IO String
strictReadFile path = withFile path ReadMode $ \h -> do
  hSetEncoding h utf8
  text <- hGetContents h
  _ <- evaluate (length text)
  pure text

-- | Containment gate: the canonical source must equal or sit under one
-- of the established roots (allowed roots plus minted staging dirs).
-- Symlink escapes fail closed here because canonicalization already
-- resolved every link before the comparison.
resolveSource :: [FilePath] -> IORef [FilePath] -> FilePath
  -> IO (Either ResourceRefusal FilePath)
resolveSource canonRoots mintedRef path = do
  outcome <- try (canonicalizePath path) :: IO (Either IOException FilePath)
  case outcome of
    Left err -> pure (Left (ioRefusal path err))
    Right canon -> do
      minted <- readIORef mintedRef
      if any (contains canon) (canonRoots ++ minted)
        then pure (Right canon)
        else pure (Left (ResourceRefusal InvalidResourcePath path
          "projected source escapes the allowed roots and minted staging; refusing"))
  where
    contains :: FilePath -> FilePath -> Bool
    contains canon root =
      canon == root || root == "/" || (root ++ "/") `isPrefixOf` canon

-- | Rehash adapter over the caller-supplied provider, same discipline
-- as 'verifyResourceDigests': a provider 'Left' maps to
-- 'DigestUnavailable', a malformed shape maps to 'MalformedResource'.
productionRehash :: [FilePath] -> IORef [FilePath] -> DigestProvider
  -> FilePath -> IO (Either ResourceRefusal String)
productionRehash canonRoots mintedRef provider path = do
  resolved <- resolveSource canonRoots mintedRef path
  case resolved of
    Left refusal -> pure (Left refusal)
    Right canon -> do
      outcome <- try (provider canon)
        :: IO (Either IOException (Either String String))
      case outcome of
        Left err -> pure (Left (ioRefusal canon err))
        Right (Left why) -> pure (Left (ResourceRefusal DigestUnavailable canon why))
        Right (Right hex)
          | isShaHex hex -> pure (Right hex)
          | otherwise -> pure (Left (ResourceRefusal MalformedResource canon
              "digest provider returned malformed SHA-256; refusing"))

productionRead :: [FilePath] -> IORef [FilePath]
  -> FilePath -> IO (Either ResourceRefusal String)
productionRead canonRoots mintedRef path = do
  resolved <- resolveSource canonRoots mintedRef path
  case resolved of
    Left refusal -> pure (Left refusal)
    Right canon -> do
      outcome <- try (strictReadFile canon) :: IO (Either IOException String)
      case outcome of
        Left err -> pure (Left (ioRefusal canon err))
        Right text -> pure (Right text)

productionSize :: [FilePath] -> IORef [FilePath]
  -> FilePath -> IO (Either ResourceRefusal Integer)
productionSize canonRoots mintedRef path = do
  resolved <- resolveSource canonRoots mintedRef path
  case resolved of
    Left refusal -> pure (Left refusal)
    Right canon -> do
      outcome <- try (getFileSize canon) :: IO (Either IOException Integer)
      case outcome of
        Left err -> pure (Left (ioRefusal canon err))
        Right size -> pure (Right size)

checkDestShape :: FilePath -> Either ResourceRefusal ()
checkDestShape path = do
  unless (not (null path) && '\0' `notElem` path)
    (Left (ResourceRefusal InvalidResourcePath path
      "empty path or NUL in projected destination; refusing"))
  unless (isAbsolute path && normalise path == path)
    (Left (ResourceRefusal MalformedResource path
      "projected destination must be canonical absolute; refusing"))

-- | Writable-dest gate: absolute canonical dest, refusing any symlink
-- form (a dangling link still answers 'getSymbolicLinkStatus', so the
-- broken form refuses too). An existing non-link dest stays writable:
-- the executor rewrites staged files in place.
ensureWritableDest :: FilePath -> IO (Either ResourceRefusal ())
ensureWritableDest path = case checkDestShape path of
  Left refusal -> pure (Left refusal)
  Right () -> do
    -- 'getSymbolicLinkStatus' never follows the final link, so this
    -- sees every link form: a dangling link still answers and still
    -- refuses. Only a symlink refuses here; other existing dests stay
    -- writable because the executor rewrites staged files in place.
    outcome <- try (getSymbolicLinkStatus path)
      :: IO (Either IOException FileStatus)
    case outcome of
      Left _ -> pure (Right ())
      Right status
        | isSymbolicLink status -> pure (Left (ResourceRefusal InvalidResourcePath path
            "projected destination is a symlink (any form, including a broken link); refusing"))
        | otherwise -> pure (Right ())

productionWrite :: FilePath -> String -> IO (Either ResourceRefusal ())
productionWrite path content = do
  cleared <- ensureWritableDest path
  case cleared of
    Left refusal -> pure (Left refusal)
    Right () -> do
      outcome <- try (do
        createDirectoryIfMissing True (takeDirectory path)
        _ <- evaluate (length content)
        writeFile path content) :: IO (Either IOException ())
      case outcome of
        Left err -> pure (Left (ioRefusal path err))
        Right () -> pure (Right ())

productionCopy :: [FilePath] -> IORef [FilePath]
  -> FilePath -> FilePath -> IO (Either ResourceRefusal ())
productionCopy canonRoots mintedRef src dst = do
  resolved <- resolveSource canonRoots mintedRef src
  case resolved of
    Left refusal -> pure (Left refusal)
    Right canon -> do
      cleared <- ensureWritableDest dst
      case cleared of
        Left refusal -> pure (Left refusal)
        Right () -> do
          outcome <- try (do
            createDirectoryIfMissing True (takeDirectory dst)
            copyFile canon dst) :: IO (Either IOException ())
          case outcome of
            Left err -> pure (Left (ioRefusal canon err))
            Right () -> pure (Right ())

-- | Existence probe: fail-closed 'True'. The executor consults this
-- only for the publish destination, so a hardening failure must read
-- as "exists" and force the publish refusal, never as "absent".
productionExists :: FilePath -> IO Bool
productionExists path = case checkDestShape path of
  Left _ -> pure True
  Right () -> do
    outcome <- try (getSymbolicLinkStatus path)
      :: IO (Either IOException FileStatus)
    case outcome of
      Right _ -> pure True
      Left _ -> do
        file <- doesFileExist path
        dir <- doesDirectoryExist path
        pure (file || dir)

-- | Staging mint under the configured work root: a process-tagged,
-- counter-suffixed directory created with owner-only 0700 permissions
-- and recorded in the minted set the publish and recache gates check.
-- Persistent mint failures throw the refusal (there is no 'Either'
-- in 'opsStage' to carry it).
productionStage :: FilePath -> IORef [FilePath] -> IORef Int -> String
  -> IO FilePath
productionStage work mintedRef counterRef pidTag = go (100 :: Int)
  where
    go :: Int -> IO FilePath
    go 0 = throwIO (ResourceRefusal UnreadableResource work
      "production staging mint exhausted its attempts; refusing")
    go n = do
      i <- atomicModifyIORef' counterRef (\c -> (c + 1, c))
      let candidate = work </> ("projected-" ++ pidTag ++ "-" ++ show i)
      outcome <- try (createDirectory candidate) :: IO (Either IOException ())
      case outcome of
        Left err
          | isAlreadyExistsError err -> go (n - 1)
          | otherwise -> throwIO (ioRefusal candidate err)
        Right () -> (do
          modeOutcome <- try (setFileMode candidate 0o700)
            :: IO (Either IOException ())
          case modeOutcome of
            Left err -> do
              _ <- try (removeDirectoryRecursive candidate)
                :: IO (Either IOException ())
              throwIO (ioRefusal candidate err)
            Right () -> do
              atomicModifyIORef' mintedRef (\ms -> (candidate : ms, ()))
              pure candidate) `onException` (do
                _ <- try (removeDirectoryRecursive candidate)
                  :: IO (Either IOException ())
                pure ())

-- | Atomic no-replace publish: the source must name a minted staging
-- directory (anything else refuses, so callers cannot redirect
-- publication at an arbitrary tree). Publication is the single
-- 'createDirectoryLink' syscall pointing the destination at the
-- staging tree (same directory-package operation the installed-
-- resources check already uses for its prefix links, so no new
-- package enters the closure): symlink(2) creation is one atomic
-- kernel op failing EEXIST on ANY pre-existing destination (file,
-- directory, or symlink including a broken link), so concurrent
-- readers observe only absent-or-complete and never an empty or
-- partial destination. The previous createDirectory-then-move design
-- closed only the overwrite race, not visibility: readers could
-- observe the just-claimed empty directory and each partially moved
-- tree. Consequences:
-- * The staging tree is RETAINED as the live tree on success (never
--   cleaned: the executor performs no cleanup on success, and
--   removing staging would destroy the published destination).
-- * Receipt @dest/relpath@ entries resolve THROUGH the link to
--   @staging/relpath@ (the executor pairs each manifest source with
--   @dest </> makeRelative staging staged@ over the staging tree
--   that is now the link target).
-- * The recache already ran pre-publish on staging (the executor
--   runs RecacheViaPinnedTool before AtomicPublish), so the live
--   tree carries its package.cache; no mode step is owed (the mint
--   already set 0700, and chmod would follow the link).
-- * Whether GHC accepts a symlinked libdir is OWED to the heavy
--   differential (unverified against a real oracle with real GHC).
-- There is no post-claim step and hence no post-claim failure: the
-- single syscall either created the link (success) or it did not
-- (refusal, with the staging left for the executor's failure-path
-- cleanup and any competing destination untouched -- no removal ever
-- runs against a destination this publish did not create). A
-- pre-existing destination stays 'InvalidResourcePath' with the
-- destination preserved.
productionPublish :: IORef [FilePath] -> FilePath -> FilePath
  -> IO (Either ResourceRefusal ())
productionPublish mintedRef src dst = do
  srcOutcome <- try (canonicalizePath src) :: IO (Either IOException FilePath)
  case srcOutcome of
    Left err -> pure (Left (ioRefusal src err))
    Right canonSrc -> do
      minted <- readIORef mintedRef
      if canonSrc `notElem` minted
        then pure (Left (ResourceRefusal InvalidResourcePath src
          "publish source is not a minted staging directory; refusing"))
        else case checkDestShape dst of
          Left refusal -> pure (Left refusal)
          Right () -> do
            linkOutcome <- try (createDirectoryLink canonSrc dst)
              :: IO (Either IOException ())
            case linkOutcome of
              Left err
                | isAlreadyExistsError err -> pure (Left (ResourceRefusal InvalidResourcePath dst
                    "publish destination already exists; refusing overwrite"))
                | otherwise -> pure (Left (ioRefusal dst err))
              Right () -> pure (Right ())

-- | Best-effort staging cleanup: every failure is swallowed, so a
-- cleanup error can never mask the refusal it accompanies.
productionCleanup :: FilePath -> IO ()
productionCleanup path = do
  _ <- try (removeDirectoryRecursive path) :: IO (Either IOException ())
  pure ()

-- | Supervised recache runner. The tool basename must be @ghc-pkg@
-- (the pinned tool itself is bound by the executor plan, which
-- already refused any ambient tool) and the staging directory must be
-- minted; the package database subdir must exist with at least one
-- @.conf@ file before anything spawns. 'ProcOk' plus a present
-- @package.cache@ plus the provider re-hash yields the receipt; every
-- other outcome maps to a refusal. See the module header: the
-- database subdir and argv are the explicitly-flagged recipe
-- assumption owed to the heavy differential.
productionRecache :: FilePath -> Double -> Double -> Double -> DigestProvider
  -> IORef [FilePath] -> ProjectedRecacheRequest
  -> IO (Either ResourceRefusal ProjectedRecacheReceipt)
productionRecache sup timeout cpu adapter provider mintedRef req = do
  let staging = recacheStageDir req
  if takeFileName tool /= "ghc-pkg"
    then pure (Left (ResourceRefusal IncompatibleResource tool
      "recache tool basename is not ghc-pkg; refusing non-pinned tool"))
    else case checkCanonicalAbsolute "projected-recache-tool" tool of
      Left refusal -> pure (Left refusal)
      Right () -> do
        stagingOutcome <- try (canonicalizePath staging)
          :: IO (Either IOException FilePath)
        case stagingOutcome of
          Left err -> pure (Left (ioRefusal staging err))
          Right canonStaging -> do
            minted <- readIORef mintedRef
            if canonStaging `notElem` minted
              then pure (Left (ResourceRefusal InvalidResourcePath staging
                "recache staging is not a minted staging directory; refusing"))
              else runDatabase canonStaging
  where
    runDatabase :: FilePath -> IO (Either ResourceRefusal ProjectedRecacheReceipt)
    runDatabase canonStaging = do
      let db = canonStaging </> "package.conf.d"
      isDir <- doesDirectoryExist db
      if not isDir
        then pure (Left (ResourceRefusal MissingResource db
          "recache package database directory is missing; refusing"))
        else do
          entriesOutcome <- try (getDirectoryContents db)
            :: IO (Either IOException [FilePath])
          case entriesOutcome of
            Left err -> pure (Left (ioRefusal db err))
            Right entries -> do
              present <- mapM (doesFileExist . (db </>))
                [e | e <- entries, ".conf" `isSuffixOf` e]
              if not (or present)
                then pure (Left (ResourceRefusal MalformedResource db
                  "recache package database has no .conf files; refusing"))
                else supervised db
    supervised :: FilePath -> IO (Either ResourceRefusal ProjectedRecacheReceipt)
    supervised db = do
      outcome <- runSupervised (SupervisedRequest sup tool
        ["--global-package-db=" ++ db, "recache"] timeout cpu adapter)
      case outcome of
        ProcOk -> do
          let cache = db </> "package.cache"
          hasCache <- doesFileExist cache
          if not hasCache
            then pure (Left (ResourceRefusal MissingResource cache
              "recache ran but produced no package.cache; refusing"))
            else do
              -- The manifest recache line binds the expected package.cache
              -- digest (bootstrap-observed once, then pinned); tool identity
              -- stays attested by the executor pin plus the basename gate above.
              hashOutcome <- try (provider cache)
                :: IO (Either IOException (Either String String))
              case hashOutcome of
                Left err -> pure (Left (ioRefusal cache err))
                Right (Left why) ->
                  pure (Left (ResourceRefusal DigestUnavailable cache why))
                Right (Right hex)
                  | isShaHex hex ->
                      pure (Right (ProjectedRecacheReceipt tool hex))
                  | otherwise -> pure (Left (ResourceRefusal MalformedResource cache
                      "digest provider returned malformed SHA-256; refusing"))
        ProcExit n -> pure (Left (ResourceRefusal IncompatibleResource tool
          ("recache tool exited " ++ show n ++ "; refusing")))
        ProcTimeout -> pure (Left (ResourceRefusal IncompatibleResource tool
          "recache tool timed out under the supervisor; refusing"))
        ProcKilled s -> pure (Left (ResourceRefusal IncompatibleResource tool
          ("recache tool died by signal " ++ show s ++ "; refusing")))
        ProcRefused why -> pure (Left (ResourceRefusal IncompatibleResource tool
          ("recache supervisor refused: " ++ why)))
    tool = recacheTool req
