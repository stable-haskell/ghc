-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Integrator-owned IO materialization for per-stage sandbox policies.
--
-- The pure renderer lives in 'CompilerPolicy' (FP loan): 'StageInputs'
-- with separate readablePaths / writableRoots / allowedExecs plus
-- pinnedEnv, and 'compilerPolicy' / 'wrapStageArgv'. This module does
-- everything the pure function cannot prove: canonicalize every path
-- once (rejecting symlink aliases on data paths), validate writable
-- roots (owned mode-0700 directories), resolve bound executables to
-- their canonical targets (keeping the recorded alias in discovery),
-- derive the pinned PATH from recorded install tool records (never
-- the ambient environment), create the child TMPDIR under an owned
-- root, stage the rendered policy file with O_EXCL at 0400 outside
-- every child-writable root, and remove exactly the file created.
--
-- Discipline mirrors 'BootValidatorPolicyFile' (O_EXCL create,
-- inode-pinned removal, owned 0700 directories, masked create with
-- the callback restored exactly once under 'finally' cleanup)
-- without weakening it: nothing here is shared with the validator
-- path, and no refusal in this module can become a launch.
module StagePolicyIO
  ( PolicyBind
  , StageEnv
  , StagedPolicy (..)
  , canonicalStagePaths
  , makePolicyDir
  , resolveExecTarget
  , stagePolicyEnv
  , toolPathVar
  , validateWritableRoots
  , withFreshPolicyRoot
  , withStagedPolicy
  , wrapRequestArgv
  ) where

import CompilerPolicy (StageInputs (..), compilerPolicy, wrapStageArgv)
import Control.Exception (IOException, finally, mask, mask_, onException, throwIO, try)
import Data.Bits ((.&.))
import Data.List (intercalate, nub)
import InstalledResources
  ( BootDoc (..)
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , bootDocs
  , discoveredLayout
  )
import System.Directory
  ( canonicalizePath
  , createDirectory
  , getPermissions
  , executable
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.FilePath (isAbsolute, normalise, takeDirectory, takeFileName, (</>), searchPathSeparator)
import System.IO
  ( Handle
  , SeekMode (AbsoluteSeek)
  , hClose
  , hFlush
  , hGetChar
  , hIsEOF
  , hPutStr
  , hSeek
  , hSetBinaryMode
  )
import System.IO.Error (catchIOError, isDoesNotExistError)
import System.Posix.Files
  ( FileStatus
  , deviceID
  , fileID
  , fileMode
  , fileOwner
  , getFdStatus
  , getSymbolicLinkStatus
  , isDirectory
  , isRegularFile
  , setFileMode
  )
import System.Posix.IO
  ( OpenFileFlags (..)
  , OpenMode (WriteOnly)
  , closeFd
  , defaultFileFlags
  , fdToHandle
  , openFd
  )
import System.Posix.Process (getProcessID)
import System.Posix.Types (DeviceID, FileID, FileMode)
import System.Posix.User (getEffectiveUserID)

maxPathChars :: Int
maxPathChars = 4096

policyFileMode :: FileMode
policyFileMode = 0o400

policyDirMode :: FileMode
policyDirMode = 0o700

-- | An already-staged per-stage policy: the caller-bound inputs it
-- was rendered from plus the materialized profile path. Callers
-- record this on the request they launch; the wrapped argv embeds
-- the original tool, so receipts keep original-tool identity
-- alongside the actual wrapper argv.
data StagedPolicy = StagedPolicy
  { spInputs :: !StageInputs
  , spProfile :: !FilePath
  }
  deriving (Eq, Show)

-- | Raw per-stage environment: canonical installed toolchain-readable
-- paths plus the pinned PATH derived from recorded install tool
-- records. Never ambient: 'stagePolicyEnv' is the only constructor
-- and it reads no process environment.
type StageEnv = ([FilePath], FilePath)

-- | The three honest states of a staging request, threaded
-- uniformly through every spawn site with no signature
-- special-casing and no call-site re-indents:
-- 'Nothing' runs the legacy unsandboxed path byte-identical
-- (fixture checks, follow-up entries: never presented as
-- policy-covered), modulo executable symlink resolution: every
-- binding resolves executables to canonical targets so argv and the
-- policy always agree, with the recorded alias kept by the caller;
-- @Just (Left why)@ refuses with the snapshot failure;
-- @Just (Right env)@ canonicalizes, validates, stages, and wraps,
-- refusing fail-closed on any violation.
type PolicyBind = Maybe (Either String StageEnv)

-- | Pinned PATH from recorded frontend tool directories. The
-- directories come from the install-bound frontend-tools record
-- ('stagePolicyEnv' canonicalizes them); ambient PATH is never
-- consulted, so a caller-controlled search path cannot escalate
-- into sandboxed children.
toolPathVar :: [FilePath] -> FilePath
toolPathVar dirs = intercalate [searchPathSeparator] dirs

-- | Trusted-boundary stage environment, derived once per
-- orchestrator entry from installed bound tool records (never per
-- spawn, never in children): the recorded frontend tool
-- directories (canonicalized, pinned as the child PATH), the
-- install-bound executable tree, the compiler/RTS/Bouncy-Castle
-- jars on the build classpath, and every recorded boot document.
-- An empty frontend-tools record refuses fail-closed: no child
-- launches with an unpinned search path.
stagePolicyEnv :: DiscoveredResources -> IO (Either String StageEnv)
stagePolicyEnv resources = do
  let layout = discoveredLayout resources
      jars = [compilerJar layout, rtsJar layout, bcprovJar layout]
      docPaths = [bootPath doc | doc <- bootDocs resources]
      -- Install roots the build children provably consume: the
      -- assembly argv names the rts classes, native, and licenses
      -- trees explicitly, and the frontend runs from its own tree
      -- (bindir plus its libdir/packageDB siblings). Each is an
      -- install-bound root from the discovery record, not a broad
      -- grant; exact loader/dylib closure beyond these stays an
      -- explicit OS-probe residual.
      installRoots =
        [ takeDirectory (takeDirectory (frontendExe layout))
        , rtsClasses layout
        , nativeDir layout
        , licensesDir layout
        ]
  dirs <- canonicalStagePaths (frontendToolsDirs resources)
  case dirs of
    Left why -> pure (Left why)
    Right [] -> pure (Left "frontend tools record is empty; refusing to launch children with an unpinned search path")
    Right canonicalDirs -> do
      reads <- canonicalStagePaths
        (nub (takeDirectory (frontendExe layout) : jars ++ docPaths ++ installRoots))
      case reads of
        Left why -> pure (Left why)
        Right canonicalReads ->
          pure (Right (nub (canonicalDirs ++ canonicalReads), toolPathVar canonicalDirs))

-- | Resolve one install-bound executable through symlinks to its
-- canonical target and require it to be executable. The recorded
-- alias stays in discovery (tool records, receipts); the target is
-- what enters allowlists and argv so policy literals match the
-- executed object. A legitimate recorded JDK alias (flat2 probe
-- precedent) resolves to its target instead of refusing; a missing
-- or non-executable target refuses fail-closed.
resolveExecTarget :: FilePath -> IO (Either String FilePath)
resolveExecTarget exec
  | null exec || any (== '\0') exec = pure (Left "bound executable path is empty or contains NUL")
  | not (isAbsolute exec) || normalise exec /= exec =
      pure (Left ("bound executable path must be canonical and absolute: " ++ exec))
  | otherwise = do
      target <- try (canonicalizePath exec) :: IO (Either IOException FilePath)
      case target of
        Left err -> pure (Left ("cannot resolve bound executable " ++ exec ++ ": " ++ show err))
        Right resolved -> do
          permitted <- try (executable <$> getPermissions resolved) :: IO (Either IOException Bool)
          case permitted of
            Left err -> pure (Left ("cannot inspect bound executable " ++ resolved ++ ": " ++ show err))
            Right False -> pure (Left ("bound executable is not executable: " ++ resolved))
            Right True -> pure (Right resolved)

-- | Canonicalize every path once. Lexical checks first (empty, NUL,
-- overlong, relative, non-normal), then 'canonicalizePath',
-- refusing when the resolved path differs: a symlink component
-- anywhere in a data path must never survive into a policy
-- allowlist. (Bound executables go through 'resolveExecTarget'
-- instead, which keeps the alias/target binding.)
canonicalStagePaths :: [FilePath] -> IO (Either String [FilePath])
canonicalStagePaths paths = do
  results <- mapM canonicalOne paths
  pure (sequence results)
  where
    canonicalOne path
      | null path || any (== '\0') path = pure (Left "stage path is empty or contains NUL")
      | length path > maxPathChars = pure (Left "stage path exceeds 4096 characters")
      | not (isAbsolute path) || normalise path /= path =
          pure (Left ("stage path must be canonical and absolute: " ++ path))
      | otherwise = do
          resolved <- try (canonicalizePath path) :: IO (Either IOException FilePath)
          pure $ case resolved of
            Left err -> Left ("cannot canonicalize stage path " ++ path ++ ": " ++ show err)
            Right actual
              | actual /= path -> Left ("stage path resolves through a noncanonical alias: " ++ path)
              | otherwise -> Right actual

-- | Every writable root must already exist as a real directory owned
-- by the effective uid with mode exactly 0700. Emptiness is NOT
-- required here: output roots accumulate build products; the policy
-- file itself is kept out of them by 'withStagedPolicy'. The
-- canonicalized paths are what get inspected: the lexical
-- spelling never bypasses the check.
validateWritableRoots :: [FilePath] -> IO (Either String ())
validateWritableRoots roots = do
  canonical <- canonicalStagePaths roots
  case canonical of
    Left why -> pure (Left why)
    Right resolved -> checkEach resolved
  where
    checkEach [] = pure (Right ())
    checkEach (root : rest) = do
      seen <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
      case seen of
        Left err -> pure (Left ("cannot inspect writable root " ++ root ++ ": " ++ show err))
        Right st -> do
          owner <- getEffectiveUserID
          let mode = fromIntegral (fileMode st) :: Int
          if isDirectory st && fileOwner st == owner && mode .&. 0o7777 == 0o700
            then checkEach rest
            else pure (Left ("writable root must be an owned mode-0700 directory: " ++ root))

-- | Policy directory rule shared by both staging entries:
-- canonical, owned mode-0700, empty, symlink-free, and outside
-- every child-writable root (a child that can write the policy
-- directory could unlink and replace the policy file). Lstat (not
-- stat) sees the directory itself, so a symlink never passes as a
-- real directory.
checkPolicyDir :: [FilePath] -> FilePath -> IO (Either String ())
checkPolicyDir writableRoots dir = do
  canonical <- canonicalStagePaths [dir]
  case canonical of
    Left why -> pure (Left why)
    Right _ -> do
      seen <- try (getSymbolicLinkStatus dir >>= \st -> listDirectory dir >>= \entries -> getEffectiveUserID >>= \owner -> pure (st, entries, owner))
      case seen of
        Left err -> pure (Left ("cannot inspect policy directory: " ++ show err))
        Right (st, entries, owner) -> do
          let mode = fromIntegral (fileMode st) :: Int
          if fileOwner st /= owner
            then pure (Left "policy directory is not owned by the current user")
            else if mode .&. 0o7777 /= 0o700
              then pure (Left "policy directory mode must be exactly 0700")
              else if not (null entries)
                then pure (Left "policy directory must be empty")
                else if any (underRoot dir) writableRoots
                  then pure (Left "policy directory must be outside child-writable roots")
                  else pure (Right ())
  where
    underRoot policy root = policy == root || (root ++ "/") `isPrefixOf` (policy ++ "/")
    isPrefixOf prefix value = take (length prefix) value == prefix

-- | Write rendered bytes with O_EXCL at 0400 and remember the
-- device/file identity so cleanup removes only the file created
-- here. Lifecycle mirrors the accepted validator-policy file:
-- exclusive create, fd-pinned identity, single-owner Handle write
-- in binary mode with flush, seek-back byte verification, then
-- exact mode/identity recheck and the single Handle close.
-- Rendered policies are ASCII-only (the pure renderer rejects
-- every non-ASCII interpolated path), so String IO is byte-exact.
-- The whole create runs masked (no restore before the identity is
-- pinned and cleanup is registered): an async cancel cannot
-- strand an unwitnessed file. Every post-pin cleanup goes through
-- the identity-guarded remover, so a replacement file is never
-- deleted on a verification failure.
stagePolicyBytes :: FilePath -> String -> IO (Either String (FilePath, DeviceID, FileID))
stagePolicyBytes dir bytes = do
  let path = dir </> "stage-policy.sb"
  result <- try (mask_ (create path)) :: IO (Either IOException (DeviceID, FileID))
  pure $ case result of
    Left err -> Left ("cannot exclusively create policy file: " ++ show err)
    Right pinned -> Right (path, fst pinned, snd pinned)
  where
    create path = do
      fd <- openFd path WriteOnly
        (defaultFileFlags { creat = Just policyFileMode, exclusive = True })
      -- O_EXCL proves we created this path, so a plain removal is
      -- safe only before the identity is pinned.
      let removePlain = removeFile path `catchIOError` \e ->
            if isDoesNotExistError e then pure () else throwIO e
      status <- getFdStatus fd `onException` (closeFd fd >> removePlain)
      owner <- getEffectiveUserID `onException` (closeFd fd >> removePlain)
      let pinned = (path, deviceID status, fileID status)
          removePinned = removeStagedPolicy pinned
      if not (isRegularFile status) || fileOwner status /= owner
        then (closeFd fd >> removePinned) >>
          ioError (userError "exclusive policy creation did not produce an owned regular file")
        else do
          handle <- fdToHandle fd `onException` (closeFd fd >> removePinned)
          -- From here the Handle owns the descriptor: exactly one
          -- close, through the Handle, on every path.
          writeAndVerify handle bytes pinned `onException` (closeQuietly handle >> removePinned)
    closeQuietly handle = hClose handle `catchIOError` \_ -> pure ()
    writeAndVerify handle rendered pinned@(path, device, file) = do
      hSetBinaryMode handle True
      hPutStr handle rendered
      hFlush handle
      hSeek handle AbsoluteSeek 0
      actual <- readAtMost (length rendered + 1) handle
      current <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
      case (actual, current) of
        (Right text, Right st)
          | text == rendered
          , isRegularFile st
          , deviceID st == device
          , fileID st == file
          , fromIntegral (fileMode st) .&. (0o7777 :: Int) == fromIntegral policyFileMode ->
            hClose handle >> pure (device, file)
        _ -> (closeQuietly handle >> removeStagedPolicy pinned) >>
          ioError (userError "created policy file failed byte or identity verification")
    readAtMost limit handle = go limit []
      where
        go remaining chars = do
          eof <- hIsEOF handle
          if eof
            then pure (Right (reverse chars))
            else if remaining == 0
              then pure (Left "policy file exceeds the rendered byte count")
              else do
                char <- hGetChar handle
                go (remaining - 1) (char : chars)

removeStagedPolicy :: (FilePath, DeviceID, FileID) -> IO ()
removeStagedPolicy (path, device, file) = do
  current <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case current of
    Right st | isRegularFile st && deviceID st == device && fileID st == file ->
      removeFile path `catchIOError` (\err -> if isDoesNotExistError err then pure () else throwIO err)
    _ -> pure ()

-- | Create an owned mode-0700 directory (no existence claim: the
-- caller must use a fresh path) and report it. The whole
-- create-lock-verify sequence runs masked: every step is fast and
-- non-blocking, and no cancel can strand an unverified directory.
-- A lock or verification failure refuses instead of claiming an
-- unlocked directory.
makePolicyDir :: FilePath -> IO (Either String FilePath)
makePolicyDir dir = mask_ $ do
  canonical <- canonicalStagePaths [takeDirectory dir]
  case canonical of
    Left why -> pure (Left why)
    Right _ -> do
      created <- try (createDirectory dir >> setFileMode dir policyDirMode)
        :: IO (Either IOException ())
      case created of
        Left err -> pure (Left ("cannot create policy directory " ++ dir ++ ": " ++ show err))
        Right () -> do
          st <- try (getSymbolicLinkStatus dir) :: IO (Either IOException FileStatus)
          case st of
            -- createDirectory is atomic on absence, so this
            -- directory is ours; an uninspectable fresh child is
            -- removed rather than leaked (ENOENT means another
            -- owner already took it, so there is nothing to do).
            Left err
              | isDoesNotExistError err ->
                  pure (Left ("cannot inspect created policy directory: " ++ show err))
              | otherwise -> do
                  removeDirectoryRecursive dir `catchIOError` \_ -> pure ()
                  pure (Left ("cannot inspect created policy directory: " ++ show err))
            Right status -> do
              owner <- getEffectiveUserID
              entries <- try (listDirectory dir) :: IO (Either IOException [FilePath])
              let mode = fromIntegral (fileMode status) :: Int
                  -- createDirectory fails on preexisting paths, so
                  -- this directory is ours; still, removal is
                  -- identity-guarded against a same-user replacement.
                  removeCreated =
                    removeOwnedDir (dir, deviceID status, fileID status)
              case entries of
                Left err -> do
                  removeCreated
                  pure (Left ("cannot inspect created policy directory: " ++ show err))
                Right _ | fileOwner status == owner
                        , mode .&. 0o7777 == fromIntegral policyDirMode
                        , isDirectory status -> pure (Right dir)
                Right _ -> do
                  removeCreated
                  pure (Left ("created policy directory failed ownership or mode verification: " ++ dir))

-- | Resolve readable paths to their canonical targets, keeping
-- both the validated original spelling and the target: reads are
-- grants, so listing both covers literal and resolved matching
-- without widening anything (writable roots stay strict below).
-- A missing or unresolvable read path refuses: no child reads
-- through an unbound alias.
resolveReadPaths :: [FilePath] -> IO (Either String [FilePath])
resolveReadPaths paths = do
  results <- mapM resolveOne paths
  pure (nub . concat <$> sequence results)
  where
    resolveOne path
      | null path || any (== '\0') path = pure (Left "stage read path is empty or contains NUL")
      | length path > maxPathChars = pure (Left "stage read path exceeds 4096 characters")
      | not (isAbsolute path) = pure (Left ("stage read path must be absolute: " ++ path))
      | otherwise = do
          resolved <- try (canonicalizePath path) :: IO (Either IOException FilePath)
          pure $ case resolved of
            Left err -> Left ("cannot resolve stage read path " ++ path ++ ": " ++ show err)
            Right actual
              -- The target is always granted (canonical, so lexically
              -- valid within the length bound); the original spelling
              -- is granted only when it is itself lexically valid, so
              -- a non-normal alias can never poison the render.
              | length actual > maxPathChars ->
                  Left "resolved stage read path exceeds 4096 characters"
              | normalise path == path -> Right [path, actual]
              | otherwise -> Right [actual]

-- | Resolve allowed executables to their canonical targets (the
-- alias stays recorded with the caller; the target is what the
-- policy literal matches). Any unresolvable entry refuses.
resolveExecPaths :: [FilePath] -> IO (Either String [FilePath])
resolveExecPaths execs = do
  results <- mapM resolveExecTarget execs
  pure (nub <$> sequence results)

-- | Stage a rendered policy for one callback and hand it the
-- EFFECTIVE inputs (resolved reads/execs, canonical writables)
-- alongside the profile path, so argv wrapping and receipts use
-- exactly the allowlisted spellings. The granted executables join
-- the readable set as literals: a granted binary must be loadable
-- for exec to succeed, and these spellings come from the allowlist
-- itself, not from guessing (wider loader/dependency closure stays
-- an explicit residual for OS probes). The policy directory must
-- already exist (owned 0700 empty, verified here); writable roots
-- must be exact canonical owned-0700 directories (aliases
-- refused). The profile is created O_EXCL 0400 with no restore
-- before its identity is pinned, and removed by inode identity
-- afterwards, even on exceptions and async cancellation: only the
-- callback is restored, under the 'finally' removal registration,
-- so no cancel strands an unowned file.
withStagedPolicy :: FilePath -> StageInputs -> ((StageInputs, FilePath) -> IO a) -> IO (Either String a)
withStagedPolicy dir inputs callback = do
  canonicalWrites <- canonicalStagePaths (writableRoots inputs)
  case canonicalWrites of
    Left why -> pure (Left why)
    Right writes -> do
      valid <- checkPolicyDir writes dir
      case valid of
        Left why -> pure (Left why)
        Right () -> do
          reads <- resolveReadPaths (readablePaths inputs)
          case reads of
            Left why -> pure (Left why)
            Right resolvedReads -> do
              execs <- resolveExecPaths (allowedExecs inputs)
              case execs of
                Left why -> pure (Left why)
                Right resolvedExecs -> do
                  writable <- validateWritableRoots writes
                  case writable of
                    Left why -> pure (Left why)
                    Right () -> mask $ \restore -> do
                      let effective = inputs
                            { readablePaths = nub (resolvedReads ++ resolvedExecs)
                            , allowedExecs = resolvedExecs
                            }
                      staged <- stagePolicyBytes dir (compilerPolicy effective)
                      case staged of
                        Left why -> pure (Left why)
                        Right pinned -> do
                          value <- restore (callback (effective, firstOf pinned)) `finally` removeStagedPolicy pinned
                          pure (Right value)
  where
    firstOf (path, _, _) = path

-- | Remove exactly the directory created here: the identity is
-- rechecked (real directory, same device/file, owned by the
-- current user) before any removal, so a replacement planted
-- between creation and cleanup is never deleted.
removeOwnedDir :: (FilePath, DeviceID, FileID) -> IO ()
removeOwnedDir (path, device, file) = do
  current <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case current of
    Right st | isDirectory st && deviceID st == device && fileID st == file -> do
      owner <- getEffectiveUserID
      if fileOwner st == owner
        then removeDirectoryRecursive path `catchIOError` \_ -> pure ()
        else pure ()
    _ -> pure ()

-- | Fresh owned-0700 policy root for sites with no caller stage
-- (digest batches, version probes): a per-process sibling the
-- orchestrator owns, removed in full afterwards. The name carries
-- the caller label plus the process id so concurrent runs cannot
-- share one; an existing path fails closed instead of being reused.
-- Creation, callback, and removal run under one mask handoff: the
-- callback is the only restored section, and removal is registered
-- with 'finally' before it starts. The created directory is
-- identity-pinned at creation and the pin is rechecked before
-- removal, so cleanup can never delete an attacker's replacement.
withFreshPolicyRoot :: FilePath -> String -> (FilePath -> IO a) -> IO (Either String a)
withFreshPolicyRoot parent label callback = do
  canonical <- canonicalStagePaths [parent]
  case canonical of
    Left why -> pure (Left why)
    Right _ -> do
      parentSt <- try (getSymbolicLinkStatus parent) :: IO (Either IOException FileStatus)
      case parentSt of
        Left err -> pure (Left ("cannot inspect policy parent: " ++ show err))
        Right st
          | not (isDirectory st) ->
              pure (Left "policy parent must be a directory")
          | otherwise -> do
              owner <- getEffectiveUserID
              let mode = fromIntegral (fileMode st) :: Int
                  -- Safe-directory rule: the parent is owned by us
                  -- and not world-writable, or it is sticky
                  -- (rename-restricted, like the system temp dir). A
                  -- world-writable non-sticky parent would let
                  -- another user preempt our fresh name or swap the
                  -- directory for a replacement mid-flight.
                  protected = (fileOwner st == owner && mode .&. 0o0002 == 0)
                    || mode .&. 0o1000 /= 0
              if not protected
                then pure (Left "policy parent is world-writable without the sticky bit; refusing")
                else mask $ \restore -> do
                  pid <- getProcessID
                  let dir = parent </> (takeFileName label ++ "-policy-" ++ show pid)
                  made <- makePolicyDir dir
                  case made of
                    Left why -> pure (Left why)
                    Right _ -> do
                      pinned <- try (getSymbolicLinkStatus dir) :: IO (Either IOException FileStatus)
                      case pinned of
                        Left err -> pure (Left ("cannot pin created policy root: " ++ show err))
                        Right pinnedSt -> do
                          let identity = (dir, deviceID pinnedSt, fileID pinnedSt)
                          value <- restore (callback dir) `finally` removeOwnedDir identity
                          pure (Right value)

-- | Wrap one tool argv through the staged profile: env -i plus
-- pinned env, then a single sandbox-exec level. The wrapped argv
-- embeds the original tool path, so receipts keep original-tool
-- identity alongside the actual wrapper argv. Never argv-derived:
-- roots and env come from the caller-bound 'StageInputs'.
wrapRequestArgv :: StageInputs -> FilePath -> [String] -> Either String [String]
wrapRequestArgv = wrapStageArgv
