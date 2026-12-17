-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Integrator-owned IO materialization for per-stage sandbox policies.
--
-- The pure renderer lives in 'CompilerPolicy' (FP loan): 'StageInputs'
-- with separate readablePaths / writableRoots / allowedExecs plus
-- pinnedEnv, and 'compilerPolicy' / 'wrapStageArgv'. Production staging
-- below renders through the named companion
-- 'compilerPolicyWithDarwinRuntime' (macOS current profile only); the
-- generic baseline-free renderer stays the separate strict seam.
-- This module does
-- everything the pure function cannot prove: canonicalize every path
-- once (rejecting symlink aliases on data paths), validate writable
-- roots (owned mode-0700 directories), validate executable aliases and
-- grant each original invocation path alongside its canonical target,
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
  , validPolicyEnvelope
  , validStagePathShape
  , validateWritableRoots
  , withFreshPolicyRoot
  , withStagedFrontendPolicy
  , withStagedPolicy
  , wrapRequestArgv
  ) where

import CompilerPolicy
  ( StageInputs (..)
  , compilerPolicyWithDarwinFrontend
  , compilerPolicyWithDarwinRuntime
  , wrapStageArgv
  )
import Control.Exception (IOException, finally, mask, mask_, onException, throwIO, try)
import Data.Bits ((.&.))
import Data.Char (isAscii, isControl)
import Data.List (intercalate, isPrefixOf, isSuffixOf, sort, sortOn)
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
  , executable
  , getPermissions
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.FilePath (isAbsolute, normalise, splitDirectories, takeDirectory, takeFileName, (</>), searchPathSeparator)
import System.IO
  ( SeekMode (AbsoluteSeek)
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
  , OpenMode (ReadWrite)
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

maxPolicyChars :: Int
maxPolicyChars = 4194304

-- Note [W194-10 Stage Policy MHU Hardening]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Fail-closed MHU (minimal hardening unit) envelope for per-stage
-- sandbox staging, folding w182-08-stage-policy-mhu:
--
-- * Empty/traversal sandbox paths refuse: every path admitted through
--   'canonicalStagePaths' (writable roots, policy directories, staged
--   environment reads) must satisfy 'validStagePathShape' — non-empty,
--   NUL/control-free, printable ASCII, within the path bound,
--   absolute, normalized, never the filesystem root itself (a root
--   read grant widens over the whole tree through the subpath rule),
--   with no trailing separator and no '..' component. Existence and
--   symlink-alias binding stay with the per-role validators; this
--   gate fails fast before any filesystem probe. 'resolveReadPaths'
--   keeps its alias-tolerant spelling rule but refuses the same
--   traversal/root shapes, so only resolved canonical targets ever
--   enter the allowlist.
-- * Missing allowlist roots refuse: 'withStagedPolicyWith' stages
--   nothing when any of readablePaths, writableRoots, or allowedExecs
--   is empty, and 'validateWritableRoots' refuses the empty set, so a
--   miswired caller can never launch under a vacuous allowlist.
-- * Corrupt policy envelopes refuse: the rendered bytes must satisfy
--   'validPolicyEnvelope' (ASCII-only, bounded, newline-terminated,
--   led by the deny-default header every 'CompilerPolicy' renderer
--   emits) before the O_EXCL create; anything else refuses instead
--   of materializing a policy file.
--
-- The deny-only fallback of the pure renderer remains the last
-- resort for malformed-but-nonempty inputs; these guards sit in
-- front of it so emptiness, traversal, and corruption never reach a
-- staged callback.

-- | A '..' component or the filesystem root itself never enters an
-- allowlist spelling: the former smuggles traversal past lexical
-- checks, the latter widens a read grant over the whole tree.
-- See Note [W194-10 Stage Policy MHU Hardening].
refusedAllowlistShape :: FilePath -> Bool
refusedAllowlistShape path = path == "/" || ".." `elem` splitDirectories path

-- | Characters a staged SBPL literal can carry without escaping:
-- printable ASCII except quote and backslash (the pure renderer's
-- conservative subset). Every staging gate shares this predicate so
-- a path the renderer cannot represent refuses at staging instead
-- of degrading the whole profile to the deny-only fallback (quote,
-- backslash, non-ASCII) or interpolating a raw control character
-- into a quoted literal (newline and friends are ASCII, so the
-- renderer's own path check alone does not stop them).
renderableStagePath :: FilePath -> Bool
renderableStagePath path =
  all isAscii path
    && not (any isControl path)
    && not (any (\c -> c == '"' || c == '\\') path)

-- | Lexical shape shared by every staged sandbox path: non-empty,
-- NUL/control-free, printable ASCII (the staged policy interpolates
-- paths into quoted SBPL, so only the pure renderer's conservative
-- subset stages), within the path bound, absolute, normalized, never
-- the filesystem root, with no trailing separator and no '..'
-- component. See Note [W194-10 Stage Policy MHU Hardening].
validStagePathShape :: FilePath -> Bool
validStagePathShape path =
  not (null path)
    && not (any (== '\0') path)
    && renderableStagePath path
    && length path <= maxPathChars
    && isAbsolute path
    && normalise path == path
    && not (refusedAllowlistShape path)
    && not ("/" `isSuffixOf` path)

-- | Rendered policy envelope: ASCII-only, bounded, newline-terminated,
-- and led by the deny-default header every 'CompilerPolicy' renderer
-- emits (the deny-only fallback satisfies this too, so malformed
-- inputs stay confined rather than unobservable). Anything else is
-- corruption and refuses before the O_EXCL create.
-- See Note [W194-10 Stage Policy MHU Hardening].
policyEnvelopeHeader :: [String]
policyEnvelopeHeader = ["(version 1)", "(deny default)"]

validPolicyEnvelope :: String -> Bool
validPolicyEnvelope rendered =
  not (null rendered)
    && length rendered <= maxPolicyChars
    && all isAscii rendered
    && "\n" `isSuffixOf` rendered
    && take (length policyEnvelopeHeader) (lines rendered) == policyEnvelopeHeader

-- B3: order-preserving dedupe in O(n log n) over 'Data.List' sorts
-- (base only: the pinned Makefile check closure exposes no
-- 'containers' package, so 'Set' is unavailable here). Each element
-- is tagged with its index, the tagged list is stably sorted by
-- value, later duplicates are dropped keeping the earliest index per
-- value, and sorting by index restores first-occurrence order.
-- Output equals 'nub' on every input.
ordNub :: Ord a => [a] -> [a]
ordNub xs = map snd (sort (keepFirst (sortOn snd (zip ([0 ..] :: [Int]) xs))))
  where
    keepFirst [] = []
    keepFirst [x] = [x]
    keepFirst (x : y : rest)
      | snd x == snd y = keepFirst (x : rest)
      | otherwise = x : keepFirst (y : rest)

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
-- policy-covered); 'Just (Right env)' keeps the caller's executable
-- spelling in argv and grants its validated alias plus canonical target,
-- since invocation names can select multicall behavior;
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
      -- grant. The transitive dylib/resource closure of the
      -- declared stage tools arrives separately through the
      -- install-bound tool runtime roots record (read-only; no
      -- PATH, allowed-executable, writable-root, or network
      -- change).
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
      readPaths <- canonicalStagePaths
        (ordNub (takeDirectory (frontendExe layout) : jars ++ docPaths ++ installRoots ++ toolRuntimeRoots resources))
      case readPaths of
        Left why -> pure (Left why)
        Right canonicalReads ->
          pure (Right (ordNub (canonicalDirs ++ canonicalReads), toolPathVar canonicalDirs))

-- | Resolve one install-bound executable through symlinks to its
-- canonical target and require it to be an executable regular
-- file. This validation function returns the target only; staged
-- policy materialization separately preserves both the caller's
-- invocation spelling and target in its grants. Directories refuse even
-- when searchable (the
-- executable bit alone does not make a directory an executable):
-- otherwise an exec-subpath read grant would silently widen over
-- the whole tree. Anything missing, non-regular, or
-- non-executable refuses fail-closed.
resolveExecTarget :: FilePath -> IO (Either String FilePath)
resolveExecTarget exec
  | null exec || any (== '\0') exec = pure (Left "bound executable path is empty or contains NUL")
  | not (renderableStagePath exec) =
      pure (Left ("bound executable path contains characters that cannot be staged (control, non-ASCII, quote, or backslash): " ++ exec))
  | not (isAbsolute exec) || normalise exec /= exec =
      pure (Left ("bound executable path must be canonical and absolute: " ++ exec))
  | otherwise = do
      seen <- try (getSymbolicLinkStatus exec) :: IO (Either IOException FileStatus)
      case seen of
        Left err -> pure (Left ("cannot inspect bound executable " ++ exec ++ ": " ++ show err))
        Right _ -> do
          target <- try (canonicalizePath exec) :: IO (Either IOException FilePath)
          case target of
            Left err -> pure (Left ("cannot resolve bound executable " ++ exec ++ ": " ++ show err))
            Right resolved -> do
              status <- try (getSymbolicLinkStatus resolved) :: IO (Either IOException FileStatus)
              case status of
                Left err -> pure (Left ("cannot inspect resolved executable " ++ resolved ++ ": " ++ show err))
                Right st
                  | not (isRegularFile st) ->
                      pure (Left ("bound executable target is not a regular file: " ++ resolved))
                  | otherwise -> do
                      permitted <- try (executable <$> getPermissions resolved) :: IO (Either IOException Bool)
                      case permitted of
                        Left err -> pure (Left ("cannot inspect bound executable " ++ resolved ++ ": " ++ show err))
                        Right False -> pure (Left ("bound executable is not executable: " ++ resolved))
                        Right True -> pure (Right resolved)

-- | Canonicalize every path once. The shape gate first
-- ('validStagePathShape'), then an explicit existence
-- stat ('canonicalizePath' alone does not require existence: the
-- directory docs explicitly allow nonexistent tails), then
-- canonicalization, refusing when the resolved path differs: a
-- symlink component anywhere in a data path must never survive
-- into a policy allowlist. (Bound executables go through
-- 'resolveExecTarget' instead, which keeps the alias/target
-- binding.) See Note [W194-10 Stage Policy MHU Hardening].
canonicalStagePaths :: [FilePath] -> IO (Either String [FilePath])
canonicalStagePaths paths = do
  results <- mapM canonicalOne paths
  pure (sequence results)
  where
    canonicalOne path
      | not (validStagePathShape path) =
          pure (Left ("stage path has a refused shape (empty, overlong, relative, root, trailing-separator, traversal, non-normal, or NUL/control/non-ASCII/quote/backslash): " ++ path))
      | otherwise = do
          seen <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
          case seen of
            Left err -> pure (Left ("cannot inspect stage path " ++ path ++ ": " ++ show err))
            Right _ -> do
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
-- spelling never bypasses the check. An empty allowlist refuses: a
-- missing writable set must never stage as a vacuous grant.
-- See Note [W194-10 Stage Policy MHU Hardening].
validateWritableRoots :: [FilePath] -> IO (Either String ())
validateWritableRoots [] =
  pure (Left "writable roots allowlist is empty; refusing to stage with missing roots")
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
        Left err -> pure (Left ("cannot inspect policy directory: " ++ show (err :: IOException)))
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
    -- B3: prefix matching uses 'Data.List.isPrefixOf' (no 'take'
    -- copy of the prefix per comparison); the local definition is gone.
    underRoot policy root = policy == root || (root ++ "/") `isPrefixOf` (policy ++ "/")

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
      -- ReadWrite: the byte verification seeks and reads the file
      -- back through the same descriptor (accepted validator-file
      -- precedent); WriteOnly would fail every valid profile here.
      fd <- openFd path ReadWrite
        (defaultFileFlags { creat = Just policyFileMode, exclusive = True })
      -- O_EXCL proves we created this path, so a plain removal is
      -- safe only before the identity is pinned. Close-then-remove
      -- chains on these failure paths use finally: the close runs,
      -- then the removal runs whether the close succeeded or threw
      -- (onException would skip the removal exactly when the close
      -- succeeded and strand the file past the ioError below).
      let removePlain = removeFile path `catchIOError` \e ->
            if isDoesNotExistError e then pure () else throwIO e
      status <- getFdStatus fd `onException` (closeFd fd `finally` removePlain)
      let pinned = (path, deviceID status, fileID status)
          removePinned = removeStagedPolicy pinned
      owner <- getEffectiveUserID `onException` (closeFd fd `finally` removePinned)
      if not (isRegularFile status) || fileOwner status /= owner
        then (closeFd fd `finally` removePinned) >>
          ioError (userError "exclusive policy creation did not produce an owned regular file")
        else do
          handle <- fdToHandle fd `onException` (closeFd fd `finally` removePinned)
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
-- unlocked directory. A failed mkdir NEVER deletes: an EEXIST loss
-- names someone else's directory, and uid equality is not creation
-- identity, so even an owned-looking preexisting path is left
-- untouched.
makePolicyDir :: FilePath -> IO (Either String FilePath)
makePolicyDir dir = do
  pinned <- makePolicyDirPinned dir
  pure (fmap (\(fresh, _, _) -> fresh) pinned)

-- | Creation twin of 'makePolicyDir' that also returns the pinned
-- device/file identity captured at creation. Internal callers that
-- must clean up afterwards (fresh roots) reuse exactly this
-- identity instead of re-statting the path, so a replacement
-- planted after creation is never deleted by cleanup.
makePolicyDirPinned :: FilePath -> IO (Either String (FilePath, DeviceID, FileID))
makePolicyDirPinned dir = mask_ $ do
  canonical <- canonicalStagePaths [takeDirectory dir]
  case canonical of
    Left why -> pure (Left why)
    Right _ -> do
      made <- try (createDirectory dir) :: IO (Either IOException ())
      case made of
        -- mkdir alone, in its own try: a failure (EEXIST on a
        -- preexisting directory, permission, missing parent) reports
        -- with no deletion. The preexisting path is not provably
        -- ours, and a failed post-create step below can only run
        -- after mkdir succeeded, so the two cases can never share
        -- cleanup.
        Left err ->
          pure (Left ("cannot create policy directory " ++ dir ++ ": " ++ show err))
        Right () -> do
          -- mkdir succeeded, masked, so this directory is ours.
          -- Pin its identity immediately and retain it through
          -- chmod and verification: every cleanup below removes
          -- only this identity, never a path re-read.
          created <- try (getSymbolicLinkStatus dir) :: IO (Either IOException FileStatus)
          case created of
            Left err ->
              pure (Left ("cannot inspect created policy directory: " ++ show err))
            Right status0 -> do
              let identity = (dir, deviceID status0, fileID status0)
              locked <- try (setFileMode dir policyDirMode) :: IO (Either IOException ())
              case locked of
                Left err -> do
                  removeOwnedDir identity
                  pure (Left ("cannot lock policy directory " ++ dir ++ ": " ++ show err))
                Right () -> do
                  final <- try (getSymbolicLinkStatus dir) :: IO (Either IOException FileStatus)
                  case final of
                    Left err -> do
                      removeOwnedDir identity
                      pure (Left ("cannot verify created policy directory: " ++ show err))
                    Right status
                      | deviceID status /= deviceID status0 || fileID status /= fileID status0 -> do
                          -- Replaced between creation and setup: our
                          -- identity no longer lives at this path, so
                          -- the guarded remover deletes nothing.
                          removeOwnedDir identity
                          pure (Left ("created policy directory replaced during setup: " ++ dir))
                      | otherwise -> do
                          owner <- getEffectiveUserID
                          entries <- try (listDirectory dir) :: IO (Either IOException [FilePath])
                          let mode = fromIntegral (fileMode status) :: Int
                          case entries of
                            Left err -> do
                              removeOwnedDir identity
                              pure (Left ("cannot inspect created policy directory: " ++ show err))
                            Right _
                              | fileOwner status == owner
                              , mode .&. 0o7777 == fromIntegral policyDirMode
                              , isDirectory status -> pure (Right identity)
                              | otherwise -> do
                                  removeOwnedDir identity
                                  pure (Left ("created policy directory failed ownership or mode verification: " ++ dir))

-- | Resolve readable paths to their canonical targets, keeping
-- both the validated original spelling and the target: reads are
-- grants, so listing both covers literal and resolved matching
-- without widening anything (writable roots stay strict below).
-- A missing or unresolvable read path refuses: no child reads
-- through an unbound alias. Traversal ('..') and root ('/') spellings
-- refuse as well, while alias tolerance for the original spelling is
-- preserved. Spellings (and resolved targets) outside the renderable
-- subset refuse too: staging them would silently degrade the whole
-- profile to the deny-only fallback or interpolate a raw control
-- character into a quoted SBPL literal.
-- See Note [W194-10 Stage Policy MHU Hardening].
resolveReadPaths :: [FilePath] -> IO (Either String [FilePath])
resolveReadPaths paths = do
  results <- mapM resolveOne paths
  pure (ordNub . concat <$> sequence results)
  where
    resolveOne path
      | null path || any (== '\0') path = pure (Left "stage read path is empty or contains NUL")
      | not (renderableStagePath path) =
          pure (Left ("stage read path contains characters that cannot be staged (control, non-ASCII, quote, or backslash): " ++ path))
      | length path > maxPathChars = pure (Left "stage read path exceeds 4096 characters")
      | not (isAbsolute path) = pure (Left ("stage read path must be absolute: " ++ path))
      | refusedAllowlistShape path =
          pure (Left ("stage read path has a refused traversal/root shape: " ++ path))
      | otherwise = do
          seen <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
          case seen of
            -- Existence is validated explicitly here too: a granted
            -- read on a path that does not exist is meaningless, and
            -- refusal must not depend on resolver tail policy.
            Left err -> pure (Left ("cannot inspect stage read path " ++ path ++ ": " ++ show err))
            Right _ -> do
              resolved <- try (canonicalizePath path) :: IO (Either IOException FilePath)
              pure $ case resolved of
                Left err -> Left ("cannot resolve stage read path " ++ path ++ ": " ++ show err)
                Right actual
                  -- The target is always granted (canonical, so lexically
                  -- valid within the length bound); the original spelling
                  -- is granted only when it is itself lexically valid, so
                  -- a non-normal alias can never poison the render.
                  | not (renderableStagePath actual) ->
                      Left ("resolved stage read path contains characters that cannot be staged: " ++ actual)
                  | length actual > maxPathChars ->
                      Left "resolved stage read path exceeds 4096 characters"
                  | normalise path == path -> Right [path, actual]
                  | otherwise -> Right [actual]

-- | Resolve allowed executables without changing their invocation names.
-- Both the validated original spelling and canonical target are policy
-- literals; argv must keep the original spelling because some executables
-- (notably multicall binaries) select behavior from argv[0]. Aliases whose
-- original path, physical parent, or target is child-writable are refused.
-- The caller must bind the entire executable symlink/component closure
-- read-only for the callback. The checks here compare resolved pathnames
-- before and after; they do not prove every intermediate component or bind
-- target inodes/hashes, and cannot prevent a same-uid race between checks and
-- execve.
resolveExecPaths
  :: [FilePath] -> [FilePath]
  -> IO (Either String [(FilePath, FilePath)])
resolveExecPaths writable execs = do
  results <- mapM resolveOne execs
  pure (sequence results)
  where
    resolveOne invocation = do
      targetResult <- resolveExecTarget invocation
      case targetResult of
        Left why -> pure (Left why)
        Right target -> do
          parentResult <- if invocation == target
            then pure (Right "")
            else try (canonicalizePath (takeDirectory invocation))
              :: IO (Either IOException FilePath)
          pure $ case parentResult of
            Left err -> Left ("cannot resolve executable alias parent " ++ invocation ++ ": " ++ show err)
            Right physicalParent
              | pathWithinAny target writable ->
                  Left ("bound executable target is child-writable: " ++ target)
              | invocation /= target && pathWithinAny invocation writable ->
                  Left ("bound executable alias path is child-writable: " ++ invocation)
              | invocation /= target && pathWithinAny physicalParent writable ->
                  Left ("bound executable alias parent is child-writable: " ++ invocation)
              | otherwise -> Right (invocation, target)

    pathWithinAny path = any (\root -> path == root || (root ++ "/") `isPrefixOf` path)

-- | Re-resolve each invocation spelling and make sure it still names the
-- exact target that was admitted before the policy callback.
verifyExecBindings :: [(FilePath, FilePath)] -> IO (Either String ())
verifyExecBindings bindings = do
  results <- mapM verifyOne bindings
  pure $ case [why | Left why <- results] of
    [] -> Right ()
    why : _ -> Left why
  where
    verifyOne (invocation, target) = do
      current <- resolveExecTarget invocation
      pure $ case current of
        Left why -> Left ("bound executable changed during staged callback: " ++ why)
        Right resolved
          | resolved == target -> Right ()
          | otherwise -> Left ("bound executable alias retargeted during staged callback: " ++ invocation)

-- | Stage a rendered policy for one callback and hand it the
-- EFFECTIVE inputs (resolved reads, validated alias/target execs,
-- canonical writables)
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
withStagedPolicy = withStagedPolicyWith compilerPolicyWithDarwinRuntime

-- | Frontend-only staging sibling: the SAME body as
-- 'withStagedPolicy' (same lexical/object/exec-binding/pre/post/
-- lifecycle checks) with only the pure renderer swapped to
-- 'compilerPolicyWithDarwinFrontend'. Existing generic/Java/digest/
-- prune callers stay on 'withStagedPolicy'; only the frontend call
-- selects this sibling. Reversible candidate: deleting the
-- frontend call-site selection restores the old profile exactly.
withStagedFrontendPolicy :: FilePath -> StageInputs -> ((StageInputs, FilePath) -> IO a) -> IO (Either String a)
withStagedFrontendPolicy = withStagedPolicyWith compilerPolicyWithDarwinFrontend

-- | Private shared parameterized renderer behind both staging
-- siblings. Body semantics are exactly the old 'withStagedPolicy'
-- body, plus the MHU fail-closed front: empty allowlists refuse
-- before any staging, and the rendered envelope is verified before
-- the O_EXCL create. The renderer argument is the ONLY parameter.
-- See Note [W194-10 Stage Policy MHU Hardening].
withStagedPolicyWith :: (StageInputs -> String) -> FilePath -> StageInputs -> ((StageInputs, FilePath) -> IO a) -> IO (Either String a)
withStagedPolicyWith render dir inputs callback
  | null (readablePaths inputs) =
      pure (Left "stage inputs grant no readable paths; refusing to stage with missing allowlist roots")
  | null (writableRoots inputs) =
      pure (Left "stage inputs grant no writable roots; refusing to stage with missing allowlist roots")
  | null (allowedExecs inputs) =
      pure (Left "stage inputs grant no executables; refusing to stage with missing allowlist roots")
  | otherwise = do
      canonicalWrites <- canonicalStagePaths (writableRoots inputs)
      case canonicalWrites of
        Left why -> pure (Left why)
        Right writes -> do
          valid <- checkPolicyDir writes dir
          case valid of
            Left why -> pure (Left why)
            Right () -> do
              readPaths <- resolveReadPaths (readablePaths inputs)
              case readPaths of
                Left why -> pure (Left why)
                Right resolvedReads -> do
                  execs <- resolveExecPaths writes (allowedExecs inputs)
                  case execs of
                    Left why -> pure (Left why)
                    Right execBindings -> do
                      writable <- validateWritableRoots writes
                      case writable of
                        Left why -> pure (Left why)
                        Right () -> mask $ \restore -> do
                          let effectiveExecs = ordNub (concatMap (\(invocation, target) -> [invocation, target]) execBindings)
                              effective = inputs
                                { readablePaths = ordNub (resolvedReads ++ effectiveExecs)
                                , allowedExecs = effectiveExecs
                                }
                              rendered = render effective
                          -- The pure renderer is the sibling's parameter:
                          -- 'withStagedPolicy' passes the Darwin runtime
                          -- renderer, 'withStagedFrontendPolicy' the
                          -- frontend renderer. The generic pure renderer
                          -- stays untouched for the strict seam.
                          -- A corrupt envelope never reaches the O_EXCL
                          -- create: it refuses here, before any file
                          -- materializes.
                          if not (validPolicyEnvelope rendered)
                            then pure (Left "rendered stage policy envelope is corrupt; refusing to stage")
                            else do
                              staged <- stagePolicyBytes dir rendered
                              case staged of
                                Left why -> pure (Left why)
                                Right pinned -> do
                                  result <- (do
                                    before <- verifyExecBindings execBindings
                                    case before of
                                      Left why -> pure (Left why)
                                      Right () -> do
                                        value <- restore (callback (effective, firstOf pinned))
                                        after <- verifyExecBindings execBindings
                                        pure $ case after of
                                          Left why -> Left why
                                          Right () -> Right value
                                    ) `finally` removeStagedPolicy pinned
                                  pure result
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
-- orchestrator owns, removed in full afterwards. The parent is
-- canonicalized once here (a legitimate system-temp alias such as
-- @/var@ or @/tmp@ resolves instead of refusing); child data
-- paths keep their strict alias validation elsewhere. The name
-- carries the caller label plus the process id so concurrent runs
-- cannot share one; an existing path fails closed instead of being
-- reused. Creation, callback, and removal run under one mask
-- handoff: the callback is the only restored section, and removal
-- is registered with 'finally' before it starts. The created
-- directory is identity-pinned at creation and the pin is
-- rechecked before removal, so cleanup can never delete an
-- attacker's replacement. The creation identity comes straight
-- from 'makePolicyDirPinned': no post-hoc re-stat, so there is no
-- failed-pin path that could guess ownership.
withFreshPolicyRoot :: FilePath -> String -> (FilePath -> IO a) -> IO (Either String a)
withFreshPolicyRoot parent label callback = do
  resolved <- try (canonicalizePath parent) :: IO (Either IOException FilePath)
  case resolved of
    Left err -> pure (Left ("cannot resolve policy parent: " ++ show err))
    Right canonical -> do
      parentSt <- try (getSymbolicLinkStatus canonical) :: IO (Either IOException FileStatus)
      case parentSt of
        Left err -> pure (Left ("cannot inspect policy parent: " ++ show err))
        Right st
          | not (isDirectory st) ->
              pure (Left "policy parent must be a directory")
          | otherwise -> do
              owner <- getEffectiveUserID
              let mode = fromIntegral (fileMode st) :: Int
                  sticky = mode .&. 0o1000 /= 0
                  -- Strict parent rule: either we own it with no
                  -- group/other write bits (an owner-0770 parent
                  -- still lets group members swap names), or it is
                  -- the root-owned sticky system temp dir, where the
                  -- sticky bit kernel-enforces the rename restriction
                  -- and a preempted name fails closed on existing
                  -- path. Any other sticky directory (untrusted
                  -- owner), any world-writable non-sticky directory,
                  -- and any group-writable parent refuses: "any
                  -- sticky" is not protection by itself.
                  protected = (fileOwner st == owner && mode .&. 0o0022 == 0)
                    || (fileOwner st == 0 && sticky)
              if not protected
                then pure (Left "policy parent is not a trusted directory; refusing")
                else mask $ \restore -> do
                  pid <- getProcessID
                  let dir = canonical </> (takeFileName label ++ "-policy-" ++ show pid)
                  made <- makePolicyDirPinned dir
                  case made of
                    Left why -> pure (Left why)
                    Right (fresh, device, file) -> do
                      let identity = (fresh, device, file)
                      value <- restore (callback fresh) `finally` removeOwnedDir identity
                      pure (Right value)

-- | Wrap one tool argv through the staged profile: env -i plus
-- pinned env, then a single sandbox-exec level. The wrapped argv
-- embeds the original tool path, so receipts keep original-tool
-- identity alongside the actual wrapper argv. Never argv-derived:
-- roots and env come from the caller-bound 'StageInputs'.
wrapRequestArgv :: StageInputs -> FilePath -> [String] -> Either String [String]
wrapRequestArgv = wrapStageArgv
