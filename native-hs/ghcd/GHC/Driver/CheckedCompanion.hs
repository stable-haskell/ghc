-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ScopedTypeVariables #-}
-- | Independent trusted binding loader for the explicit-only C companion.
--
-- Note [Checked companions are provisioned data, not ambient authority]:
-- an ambient @GHC_JVM_CHECKED_C_BINDING@ value is never authority (the
-- leak136 review showed that env-only acceptance bypassed every check).
-- The only authority accepted here is the immutable trusted index named
-- by @GHC_JVM_TEST_C_INDEX@: an absolute
-- @/nix/store/<32 nixhash>-ghc-jvm-pixel-c-companions/manifest.json@ path
-- holding canonical (sorted-key, compact, no trailing newline) JSON of
-- shape @{version:1,libraries:[{image,sha256,sources,symbols}]}@ where
-- per library @sources@ maps plain basenames (exactly one @.c@, zero or
-- more @.h@) to lowercase hex SHA-256 digests and @symbols@ maps strict
-- C identifiers to allowed ABIs: either the canonical zero-parameter
-- @void->void@, the sole nullary value shape @void->int64@, or 1..8
-- signed integral parameters drawn from
-- @int8,int16,int32,int64@ plus the pointer-sized @intptr@/
-- @uintptr@ lanes (C @intptr_t@/@uintptr_t@, the GHC @int@/
-- @word@ reps) and a @void@ result (the unchanged void-result
-- grammar; pointer lanes are admitted only toward @void@), or
-- the distinct value-result grammar:
-- 1..10 parameters drawn from
-- @int8,int16,int32,int64,uint8,uint16,uint32@ and a single result
-- drawn from that same seven-token set, or one of the two exact
-- pointer signatures @uint8*->uint8@ and @void**->uint8@. See
-- 'validSignature'. Only the provisioned index supplies symbol names.
-- Exact staged-byte hashes gate selection before any binding is trusted.
-- An index may carry many libraries. A matched library carries
-- 1..8 distinct symbols for its one image and one @.c@ (as in
-- T11983): the plural door 'loadBindingsInWorkingDir' validates
-- and returns every member, while the singular doors
-- ('loadBinding', 'loadBindingInWorkingDir') still require
-- exactly one symbol and refuse a multi-symbol library.
--
-- 'loadBinding' is called by the driver only for an explicit bare @.c@
-- positional with a matching @.hs@ link.  Under an effective
-- @-working-dir@ the driver calls 'loadBindingInWorkingDir' with that
-- one explicitly named relative directory word ('loadBinding' is
-- exactly the no-working-dir case): the word must pass the driver
-- working-dir grammar, resolve to an existing directory inside the
-- canonical invocation directory, and every declared source must
-- resolve inside that resolved directory -- the same confinement
-- the testsuite wrapper applies to its staged reads, with no
-- fallback to the invocation directory and no extra search
-- directories.  It returns
-- @Right \"<image sha256>:<symbol>:<signature>\"@ only after every check
-- passes; every refusal is a deterministic @Left@ and no exception
-- escapes.  Nothing is ever built on the inspected files: they are only
-- opened read-only with @O_NONBLOCK@, status-checked on that actual
-- descriptor, and read capped at @bound + 1@ bytes (the driver stages
-- cwd sources as symlinks, so a staged symlink is followed only to a
-- bounded regular file, and content authority is the pinned hash,
-- never the path).  Traversal, specials (FIFO/device/directory),
-- oversize inputs, and tampered content all refuse deterministically.
--
-- The manifest and the selected image are not cwd sources: they are
-- read only through the pinned immutable store, and before any use
-- they must match the trust the RTS loader enforces on the same
-- entries -- the shared store directory, the manifest, and the image
-- are each a non-symbolic-link directory/regular file, owned by
-- UID 0, with no write permission bit for anyone.  Identity is pinned
-- around the open: a pre-open @lstat@ (which never blocks on a FIFO)
-- must pass that predicate, the descriptor is then opened
-- @O_NONBLOCK@, and @fstat@ on the actual descriptor must pass the
-- same predicate with device/inode, mode, owner, and size identical
-- to the pre-open @lstat@ (and the parent directory re-@lstat@ed with
-- unchanged identity), so a swap between check and open refuses
-- instead of being followed or hashed into acceptance.  The
-- post-open half of that pinning is factored into the unexported
-- 'trustedOpenVerdict' (pure pre/post status comparison) and
-- 'inspectTrustedFd' (descriptor @fstat@ plus capped read), both
-- reached only through 'readTrustedBoundedRegular' with the fixed
-- trusted predicate; neither is exported, so no caller can supply
-- its own predicate or pre-open status.  Staged
-- @.c@/@.h@ sources keep their existing bounded-regular handling.
--
-- Hashing uses the OS library via 'PkgCasHash.sha256Checked' (never a
-- hand-written digest) and the index is decoded with
-- 'LinkMetadata.parseCanonical' (never a hand-written JSON parser).
module GHC.Driver.CheckedCompanion
  ( loadBinding
  , loadBindingInWorkingDir
  , loadBindings
  , loadBindingsInWorkingDir
  , validSignature
  , verifyTrustedEntry
  ) where

import Control.Exception (IOException, bracket, try)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Internal as BI
import Data.List (nub)
import Foreign.Ptr (plusPtr)
import LinkMetadata (JVal (..))
import qualified LinkMetadata as LM
import PkgCasHash (sha256Checked, toHexLower)
import System.Directory (canonicalizePath)
import System.Environment (lookupEnv)
import System.FilePath ((</>), takeDirectory)
import System.IO.Error (ioeGetErrorType)
import System.Posix.Files
  ( FileStatus
  , deviceID
  , fileID
  , fileMode
  , fileOwner
  , fileSize
  , getFdStatus
  , getSymbolicLinkStatus
  , groupWriteMode
  , intersectFileModes
  , isDirectory
  , isRegularFile
  , isSymbolicLink
  , nullFileMode
  , otherWriteMode
  , ownerWriteMode
  , unionFileModes
  )
import System.Posix.IO
  ( OpenFileFlags (..)
  , OpenMode (..)
  , closeFd
  , defaultFileFlags
  , fdReadBuf
  , openFd
  )
import System.Posix.Types (Fd, FileMode)

-- | The only accepted result shape: @\"<64 lower sha>:<symbol>:<sig>\"@.
loadBinding :: FilePath -> IO (Either String String)
loadBinding = loadBindingInWorkingDir Nothing

-- | 'loadBinding' scoped to an effective @-working-dir@: @Nothing@
-- is the invocation-directory lane, exactly 'loadBinding'; @Just wd@
-- authenticates the same plain basename and every manifest-declared
-- source only under the one confined directory @wd@ names (see the
-- module header).  Every refusal is a deterministic @Left@; no
-- exception escapes.
loadBindingInWorkingDir :: Maybe FilePath -> FilePath -> IO (Either String String)
loadBindingInWorkingDir workingDir supplied = do
  verified <- loadBindingsInWorkingDir workingDir supplied
  case verified of
    Right [one] -> pure (Right one)
    Right _ -> pure (Left "checked-companion: library must carry exactly one allowed symbol")
    Left err -> pure (Left err)

-- | 'loadBindingsInWorkingDir' scoped to the invocation directory:
-- exactly its @Nothing@ case.
loadBindings :: FilePath -> IO (Either String [String])
loadBindings = loadBindingsInWorkingDir Nothing

-- | Plural door: validate the matched library (1..8 distinct
-- symbols, one image, every staged source and the image digest)
-- and return one @\"<image sha256>:<symbol>:<signature>\"@ string
-- per symbol, in manifest order. Every refusal is a deterministic
-- @Left@; no exception escapes.
loadBindingsInWorkingDir :: Maybe FilePath -> FilePath -> IO (Either String [String])
loadBindingsInWorkingDir workingDir supplied = do
  result <- try (loadBindingsChecked workingDir supplied)
  case result of
    Left (ioErr :: IOException) ->
      pure (Left ("checked-companion: io: " ++ show (ioeGetErrorType ioErr)))
    Right verdict -> pure verdict

-- ------------------------------------------------------------ bounds

-- | Byte bounds for the three read classes.  Anything past the bound is
-- refused before and after reading, so an over-large or swapped file can
-- never be hashed into acceptance.
maxManifestBytes, maxSourceBytes, maxImageBytes :: Int
maxManifestBytes = 1048576
maxSourceBytes = 1048576
maxImageBytes = 67108864

indexEnvVar :: String
indexEnvVar = "GHC_JVM_TEST_C_INDEX"

-- ------------------------------------------------------------ pipeline

loadBindingsChecked :: Maybe FilePath -> FilePath -> IO (Either String [String])
loadBindingsChecked workingDir supplied = do
  case validateSupplied supplied of
    Left err -> pure (Left err)
    Right () ->
      case validateWorkingDirWord workingDir of
        Left err -> pure (Left err)
        Right () -> do
          indexEnv <- lookupEnv indexEnvVar
          case indexEnv of
            Nothing -> pure (Left ("checked-companion: " ++ indexEnvVar ++ " unset"))
            Just indexPath ->
              case validateIndexPath indexPath of
                Left err -> pure (Left err)
                Right () -> resolveBinding workingDir supplied indexPath

resolveBinding :: Maybe FilePath -> FilePath -> FilePath -> IO (Either String [String])
resolveBinding workingDir supplied indexPath = do
  manifestBytes <- readTrustedBoundedRegular indexPath maxManifestBytes "index"
  case manifestBytes of
    Left err -> pure (Left err)
    Right bytes ->
      case decodeIndex bytes of
        Left err -> pure (Left err)
        Right libraries ->
          case findLibrary supplied libraries of
            Left err -> pure (Left err)
            Right lib -> verifyLibrary workingDir lib indexPath

verifyLibrary :: Maybe FilePath -> Library -> FilePath -> IO (Either String [String])
verifyLibrary workingDir lib indexPath = do
  staging <- resolveStagingRoot workingDir
  case staging of
    Left err -> pure (Left err)
    Right root -> verifyLibraryAt root lib indexPath

verifyLibraryAt :: Maybe FilePath -> Library -> FilePath -> IO (Either String [String])
verifyLibraryAt root lib indexPath = do
  sourcesOk <- verifySources root (libSources lib)
  case sourcesOk of
    Left err -> pure (Left err)
    Right () -> do
      imageBytes <- readTrustedBoundedRegular
                      (takeDirectory indexPath </> libImage lib)
                      maxImageBytes "image"
      case imageBytes of
        Left err -> pure (Left err)
        Right bytes ->
          case checkHash bytes (libSha256 lib) "image" of
            Left err -> pure (Left err)
            Right imageHex ->
              if null (libSymbols lib) || length (libSymbols lib) > 8
                   || length (nub (map fst (libSymbols lib))) /= length (libSymbols lib)
                   || not (all (\(symbol, signature) -> isStrictIdent symbol && validSignature signature) (libSymbols lib))
                then pure (Left "checked-companion: library must carry 1..8 distinct allowed symbols")
                else pure (Right [imageHex ++ ":" ++ symbol ++ ":" ++ signature
                                  | (symbol, signature) <- libSymbols lib])

-- | Re-verify every staged source (the @.c@ and each header, in
-- manifest order) against its pinned digest.  The root is the
-- resolved staging directory under a @-working-dir@ ('Just'), or
-- the invocation directory itself (@Nothing@, the unchanged
-- lexical-basename lane).
verifySources :: Maybe FilePath -> [(String, String)] -> IO (Either String ())
verifySources _root [] = pure (Right ())
verifySources root ((name, expected) : rest) = do
  payload <- readStagedSource root name
  case payload of
    Left err -> pure (Left err)
    Right bytes ->
      case checkHash bytes expected "source" of
        Left err -> pure (Left err)
        Right _ -> verifySources root rest

-- | Read one declared staged source.  Without a working-dir the
-- plain basename is read exactly as before (a staged symlink is
-- followed only to a bounded regular file and the pinned hash is
-- the authority).  Under a working-dir the source must first
-- canonicalize inside the resolved staging root -- a missing,
-- dangling, looping, or escaping (symlink/traversal) source refuses
-- before any content is read -- and is then read through the same
-- bounded descriptor path, so directory/FIFO/oversize refusals and
-- the hash check are identical on both lanes.
readStagedSource :: Maybe FilePath -> String -> IO (Either String B.ByteString)
readStagedSource Nothing name =
  readBoundedRegular name maxSourceBytes "source"
readStagedSource (Just root) name = do
  resolved <- try (canonicalizePath (root </> name)) :: IO (Either IOException FilePath)
  case resolved of
    Left ioErr ->
      pure (Left ("checked-companion: source is not a resolvable regular file under -working-dir: "
                  ++ name ++ ": " ++ show (ioeGetErrorType ioErr)))
    Right actual
      | pathInsideDir root actual ->
          readBoundedRegular (root </> name) maxSourceBytes "source"
      | otherwise ->
          pure (Left ("checked-companion: source escapes the -working-dir staging root: " ++ name))

-- | Pure grammar gate for the working-dir word, before any index or
-- file is touched: the driver's own @-working-dir@ grammar -- a
-- nonempty relative path of components
-- @[A-Za-z0-9_][A-Za-z0-9_.-]*@, so absolute, dash-led, blank,
-- whitespace, empty-component, @.@ and @..@ words all refuse.
-- @Nothing@ (no effective working-dir) always passes.
validateWorkingDirWord :: Maybe FilePath -> Either String ()
validateWorkingDirWord Nothing = Right ()
validateWorkingDirWord (Just wd)
  | validWorkingDirWord wd = Right ()
  | otherwise =
      Left ("checked-companion: -working-dir value is not a safe relative directory word: " ++ wd)

validWorkingDirWord :: String -> Bool
validWorkingDirWord wd =
  not (null wd) && all validWorkingDirSeg (splitOnChar '/' wd)

validWorkingDirSeg :: String -> Bool
validWorkingDirSeg (c : cs) =
  (isAlphaNumChar c || c == '_')
    && all (\x -> isAlphaNumChar x || x == '.' || x == '-' || x == '_') cs
validWorkingDirSeg [] = False

-- | Resolve the staging root for declared sources: @Nothing@ keeps
-- the invocation directory; @Just wd@ (grammar already validated)
-- must name an existing directory resolving inside the canonical
-- invocation directory, exactly as the testsuite wrapper confines
-- its staged reads.  There is no fallback: a missing, non-directory,
-- or escaping working-dir refuses deterministically.
resolveStagingRoot :: Maybe FilePath -> IO (Either String (Maybe FilePath))
resolveStagingRoot Nothing = pure (Right Nothing)
resolveStagingRoot (Just wd) = do
  cwdR <- try (canonicalizePath ".") :: IO (Either IOException FilePath)
  case cwdR of
    Left ioErr ->
      pure (Left ("checked-companion: cannot resolve the invocation directory: "
                  ++ show (ioeGetErrorType ioErr)))
    Right cwd -> do
      rootR <- try (canonicalizePath wd) :: IO (Either IOException FilePath)
      case rootR of
        Left ioErr ->
          pure (Left ("checked-companion: -working-dir does not name an existing directory: "
                      ++ wd ++ ": " ++ show (ioeGetErrorType ioErr)))
        Right root -> do
          dirR <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
          case dirR of
            Left ioErr ->
              pure (Left ("checked-companion: -working-dir is inaccessible: "
                          ++ wd ++ ": " ++ show (ioeGetErrorType ioErr)))
            Right dirStatus
              | not (isDirectory dirStatus) ->
                  pure (Left ("checked-companion: -working-dir is not a directory: " ++ wd))
              | pathInsideDir cwd root -> pure (Right (Just root))
              | otherwise ->
                  pure (Left ("checked-companion: -working-dir escapes the invocation directory: " ++ wd))

-- | Is the canonical path @p@ the canonical directory @dir@ itself
-- or underneath it?  Both sides are canonical
-- ('canonicalizePath'), so a string prefix test on a separator
-- boundary is exact.
pathInsideDir :: FilePath -> FilePath -> Bool
pathInsideDir dir p
  | dir == "/" = "/" `isPrefixStr` p
  | otherwise = p == dir || (dir ++ "/") `isPrefixStr` p

-- | Hash a just-read payload and compare against its pinned digest,
-- returning the computed lowercase hex digest on success.
checkHash :: B.ByteString -> String -> String -> Either String String
checkHash payload expected label =
  case sha256Checked payload of
    Nothing -> Left ("checked-companion: " ++ label ++ " exceeds checked hash domain")
    Just digest ->
      let actual = toHexLower digest
      in if actual == expected
           then Right actual
           else Left ("checked-companion: " ++ label ++ " hash mismatch")

-- ------------------------------------------------------------ reading

-- | Read one bounded regular file through its opened descriptor.
-- The file is opened @ReadOnly@ with @O_NONBLOCK@ (so opening a FIFO
-- can never stall), then @getFdStatus@ on that actual descriptor must
-- name a regular file within the bound, then at most @bound + 1@ bytes
-- are read from the descriptor and the count is rechecked.  No
-- pathname status or pathname read is used, so a file swapped between
-- check and read cannot widen the bound.  Ownership is exception-safe:
-- 'bracket' closes the descriptor on every exit path, and a close
-- failure on a read-only descriptor never masks the verdict.
readBoundedRegular :: FilePath -> Int -> String -> IO (Either String B.ByteString)
readBoundedRegular path bound label =
  bracket acquire closeQuietly inspectFd
  where
    acquire =
      openFd path ReadOnly defaultFileFlags { nonBlock = True, cloexec = True }
    inspectFd fd = do
      status <- getFdStatus fd
      if not (isRegularFile status)
        then pure (Left ("checked-companion: " ++ label ++ " is not a regular file"))
        else
          if fileSize status > fromIntegral bound
            then pure (Left ("checked-companion: " ++ label ++ " exceeds size bound"))
            else do
              let expected = fromIntegral (fileSize status)
              payload <- readCapped fd (expected + 1)
              if B.length payload /= expected
                then pure (Left ("checked-companion: " ++ label ++ " size changed during read"))
                else pure (Right payload)

-- ------------------------------------------------------------ trusted store
--
-- The RTS loader refuses a pinned store entry that is a symlink, is
-- writable by anyone, or is not root-owned.  The manifest and image
-- reads below enforce exactly that predicate in Haskell before use,
-- with identity pinned around the open as described in the module
-- header.  Cwd sources never go through here: their authority is the
-- pinned hash over the staged symlink target, unchanged.

-- | Any write permission bit (owner, group, or other).
writeModes :: FileMode
writeModes = unionFileModes ownerWriteMode
               (unionFileModes groupWriteMode otherWriteMode)

-- | The trusted-store predicate on one already-obtained status:
-- non-symlink, directory or regular file as required, UID 0, and no
-- write bit for anyone.  @what@ names the entry in refusals.
trustedStatus :: String -> Bool -> FileStatus -> Either String ()
trustedStatus what expectDirectory status
  | isSymbolicLink status =
      Left ("checked-companion: " ++ what ++ " is a symbolic link")
  | expectDirectory && not (isDirectory status) =
      Left ("checked-companion: " ++ what ++ " is not a directory")
  | not expectDirectory && not (isRegularFile status) =
      Left ("checked-companion: " ++ what ++ " is not a regular file")
  | (fileMode status `intersectFileModes` writeModes) /= nullFileMode =
      Left ("checked-companion: " ++ what ++ " is writable and therefore not immutable")
  | fileOwner status /= 0 =
      Left ("checked-companion: " ++ what ++ " is not owned by UID 0")
  | otherwise = Right ()

-- | The trusted-store predicate shape: @what@ names the entry, the
-- boolean selects the directory shape, and the status is one entry
-- already obtained by @lstat@ or @fstat@.  Internal only:
-- 'readTrustedBoundedRegular' always passes 'trustedStatus'.
type TrustedPredicate = String -> Bool -> FileStatus -> Either String ()

-- | Stable file identity: same device and inode.
sameIdentity :: FileStatus -> FileStatus -> Bool
sameIdentity before after =
  deviceID before == deviceID after && fileID before == fileID after

-- | Verify one pinned store entry by @lstat@ alone (never opens, so
-- a FIFO cannot block): the second argument selects the directory
-- shape (@True@) or the regular-file shape (@False@).  IO failures
-- (e.g. a missing path) propagate as exceptions for the caller to
-- refuse, exactly as the descriptor reads below behave inside
-- 'loadBinding'.
verifyTrustedEntry :: FilePath -> Bool -> IO (Either String ())
verifyTrustedEntry path expectDirectory = do
  status <- getSymbolicLinkStatus path
  pure (trustedStatus what expectDirectory status)
  where
    what = if expectDirectory then "trusted directory" else "trusted file"

-- | Read one bounded trusted regular file (the manifest or the
-- selected image) with identity pinned around the open.  The parent
-- directory is @lstat@ed and must pass the trusted predicate before
-- the file is touched; the file itself is @lstat@ed pre-open (which
-- cannot block on a FIFO), opened @ReadOnly@ with @O_NONBLOCK@, and
-- @fstat@ on that actual descriptor must pass the same predicate
-- with device/inode, mode, owner, and size identical to the
-- pre-open @lstat@, and the parent directory re-@lstat@ed with
-- unchanged identity.  Any swap refuses deterministically; size
-- bound, capped read, and exception behaviour then match
-- 'readBoundedRegular'.
readTrustedBoundedRegular :: FilePath -> Int -> String -> IO (Either String B.ByteString)
readTrustedBoundedRegular = readTrustedWith trustedStatus

-- | 'readTrustedBoundedRegular' with the status predicate explicit.
-- Unexported: the only production caller passes 'trustedStatus'
-- above, so the predicate cannot be substituted by any installed
-- caller.  The parent directory is checked before the file is
-- touched and the file is @lstat@ed pre-open; only a passing pre
-- status reaches the @O_NONBLOCK@ open whose descriptor is then
-- inspected (and always closed) by 'inspectTrustedFd'.
readTrustedWith :: TrustedPredicate -> FilePath -> Int -> String -> IO (Either String B.ByteString)
readTrustedWith predicate path bound label = do
  dirBefore <- getSymbolicLinkStatus (takeDirectory path)
  case predicate (label ++ " directory") True dirBefore of
    Left err -> pure (Left err)
    Right () -> do
      pre <- getSymbolicLinkStatus path
      case predicate label False pre of
        Left err -> pure (Left err)
        Right () ->
          bracket
            (openFd path ReadOnly defaultFileFlags { nonBlock = True, cloexec = True })
            closeQuietly
            (inspectTrustedFd predicate path bound label dirBefore pre)

-- | Pure post-open verdict: the descriptor status and the
-- re-@lstat@ed parent directory must both pass the predicate, the
-- descriptor identity (device/inode, mode, owner, size) must match
-- the pre-open status exactly, the parent identity must be
-- unchanged, and the size must be within @bound@.  Unexported; the
-- only production caller is 'inspectTrustedFd'.
trustedOpenVerdict :: TrustedPredicate -> String -> FileStatus -> FileStatus -> FileStatus -> FileStatus -> Int -> Either String ()
trustedOpenVerdict predicate label dirBefore pre status dirAfter bound =
  case predicate label False status of
    Left err -> Left err
    Right () ->
      case predicate (label ++ " directory") True dirAfter of
        Left err -> Left err
        Right () ->
          if not (sameIdentity pre status)
               || fileMode pre /= fileMode status
               || fileOwner pre /= fileOwner status
               || fileSize pre /= fileSize status
            then Left ("checked-companion: " ++ label ++ " changed identity during open")
            else
              if not (sameIdentity dirBefore dirAfter)
                then Left ("checked-companion: " ++ label ++ " directory changed identity during open")
                else
                  if fileSize status > fromIntegral bound
                    then Left ("checked-companion: " ++ label ++ " exceeds size bound")
                    else Right ()

-- | Inspect one already-open descriptor: @fstat@ it, re-@lstat@
-- its parent directory, apply 'trustedOpenVerdict', then read
-- capped at the descriptor size.  Unexported and never closes the
-- descriptor: the production caller ('readTrustedWith') owns it
-- through 'bracket', so every refusal above still closes it.
inspectTrustedFd :: TrustedPredicate -> FilePath -> Int -> String -> FileStatus -> FileStatus -> Fd -> IO (Either String B.ByteString)
inspectTrustedFd predicate path bound label dirBefore pre fd = do
  status <- getFdStatus fd
  dirAfter <- getSymbolicLinkStatus (takeDirectory path)
  case trustedOpenVerdict predicate label dirBefore pre status dirAfter bound of
    Left err -> pure (Left err)
    Right () -> do
      let expected = fromIntegral (fileSize status)
      payload <- readCapped fd (expected + 1)
      if B.length payload /= expected
        then pure (Left ("checked-companion: " ++ label ++ " size changed during read"))
        else pure (Right payload)

closeQuietly :: Fd -> IO ()
closeQuietly fd = do
  closed <- try (closeFd fd)
  case closed of
    Left (_ :: IOException) -> pure ()
    Right () -> pure ()

-- | Read at most @limit@ bytes from @fd@ into one capped buffer,
-- stopping at EOF.  The allocation is exactly @limit@, so a file
-- grown after the descriptor status check still cannot force an
-- unbounded read: the caller rechecks the length against its bound.
readCapped :: Fd -> Int -> IO B.ByteString
readCapped fd limit = BI.createUptoN limit fill
  where
    fill buf = loop 0 buf
    loop offset buf
      | offset >= limit = pure offset
      | otherwise = do
          got <- fdReadBuf fd (buf `plusPtr` offset) (fromIntegral (limit - offset))
          let count = fromIntegral got :: Int
          if count == 0
            then pure offset
            else loop (offset + count) buf

-- ------------------------------------------------------------ index path

-- | Pin the index location exactly:
-- @/nix/store/<32 nixhash>-ghc-jvm-pixel-c-companions/manifest.json@.
validateIndexPath :: FilePath -> Either String ()
validateIndexPath path =
  case stripPrefixStr "/nix/store/" path of
    Nothing -> Left indexShapeErr
    Just rest ->
      case splitAtBounded 32 rest of
        Nothing -> Left indexShapeErr
        Just (hashPart, suffix) ->
          if length hashPart == 32
               && all isNixHashChar hashPart
               && suffix == "-ghc-jvm-pixel-c-companions/manifest.json"
            then Right ()
            else Left indexShapeErr
  where
    indexShapeErr =
      "checked-companion: " ++ indexEnvVar
        ++ " is not an immutable /nix/store/<32>-ghc-jvm-pixel-c-companions/manifest.json path"

isNixHashChar :: Char -> Bool
isNixHashChar c = c `elem` "0123456789abcdfghijklmnpqrsvwxyz"

stripPrefixStr :: String -> String -> Maybe String
stripPrefixStr [] rest = Just rest
stripPrefixStr (c : cs) (d : ds)
  | c == d = stripPrefixStr cs ds
stripPrefixStr _ _ = Nothing

splitAtBounded :: Int -> String -> Maybe (String, String)
splitAtBounded n s =
  if length s >= n then Just (splitAt n s) else Nothing

-- ------------------------------------------------------------ model

data Library = Library
  { libImage :: String
  , libSha256 :: String
  , libSources :: [(String, String)]
  , libSymbols :: [(String, String)]
  }

findLibrary :: FilePath -> [Library] -> Either String Library
findLibrary supplied libraries =
  case [lib | lib <- libraries, carriesSource lib supplied] of
    [lib] -> Right lib
    [] -> Left "checked-companion: no trusted library for supplied source"
    _ -> Left "checked-companion: ambiguous trusted library for supplied source"

carriesSource :: Library -> String -> Bool
carriesSource lib name = any (\(n, _) -> n == name) (libSources lib)

-- ------------------------------------------------------------ decoding

decodeIndex :: B.ByteString -> Either String [Library]
decodeIndex bytes = do
  text <- bytesToAscii bytes
  value <- LM.parseCanonical text
  if LM.renderCanonical value == text
    then decodeLibraries value
    else Left "checked-companion: index is not canonical JSON"

bytesToAscii :: B.ByteString -> Either String String
bytesToAscii bytes =
  if B.all (< 128) bytes
    then Right (BC.unpack bytes)
    else Left "checked-companion: index is not ASCII canonical JSON"

decodeLibraries :: JVal -> Either String [Library]
decodeLibraries value = do
  fields <- asObject "index" value
  checkKeys "index" ["libraries", "version"] fields
  version <- fieldValue "index" "version" fields
  case version of
    JNum 1 -> Right ()
    _ -> Left "checked-companion: index version must be 1"
  librariesVal <- fieldValue "index" "libraries" fields
  entries <- asArray "libraries" librariesVal
  if null entries || length entries > 128
    then Left "checked-companion: index library count is outside 1..128"
    else do
      libraries <- mapM decodeLibrary entries
      case uniqueImages libraries && uniqueCSources libraries && uniqueSha256 libraries of
        True -> Right libraries
        False -> Left "checked-companion: index libraries must be unambiguous"

uniqueSha256 :: [Library] -> Bool
uniqueSha256 libraries =
  let digests = map libSha256 libraries
  in length (nub digests) == length digests

uniqueImages :: [Library] -> Bool
uniqueImages libraries =
  let images = map libImage libraries
  in length (nub images) == length images

uniqueCSources :: [Library] -> Bool
uniqueCSources libraries =
  let names = [fst pair | lib <- libraries, pair <- libSources lib, isCSourceName (fst pair)]
  in length (nub names) == length names

decodeLibrary :: JVal -> Either String Library
decodeLibrary value = do
  fields <- asObject "library" value
  checkKeys "library" ["image", "sha256", "sources", "symbols"] fields
  image <- stringField "library" "image" fields
  digest <- stringField "library" "sha256" fields
  sourcesVal <- fieldValue "library" "sources" fields
  symbolsVal <- fieldValue "library" "symbols" fields
  sources <- decodeStringMap "sources" sourcesVal
  symbols <- decodeStringMap "symbols" symbolsVal
  if not (isImageName image)
    then Left "checked-companion: library image is not a plain .dylib/.so basename"
    else
      if not (isLowerHex64 digest)
        then Left "checked-companion: library sha256 is not 64 lowercase hex"
        else
          if null sources || length sources > 64
            then Left "checked-companion: library source count is outside 1..64"
            else
              if not (all (validSourceName . fst) sources)
                     || not (all (isLowerHex64 . snd) sources)
                then Left "checked-companion: library source names/digests are malformed"
                else
                  if length [name | (name, _) <- sources, isCSourceName name] /= 1
                    then Left "checked-companion: library must carry exactly one .c source"
                    else
                      if null symbols || length symbols > 8
                           || length (nub (map fst symbols)) /= length symbols
                        then Left "checked-companion: library must carry 1..8 distinct symbols"
                        else
                          if not (all (isStrictIdent . fst) symbols)
                                 || not (all (validSignature . snd) symbols)
                            then Left "checked-companion: library symbol/signature is malformed"
                            else Right Library
                                   { libImage = image
                                   , libSha256 = digest
                                   , libSources = sources
                                   , libSymbols = symbols
                                   }

decodeStringMap :: String -> JVal -> Either String [(String, String)]
decodeStringMap label value =
  case asObject label value of
    Left err -> Left err
    Right fields
      | length (nub (map fst fields)) /= length fields ->
          Left ("checked-companion: " ++ label ++ " carries duplicate keys")
      | otherwise -> mapM checkEntry fields
  where
    checkEntry (name, JStr text) = Right (name, text)
    checkEntry (name, _) =
      Left ("checked-companion: " ++ label ++ " entry \"" ++ name ++ "\" must be a string")

asObject :: String -> JVal -> Either String [(String, JVal)]
asObject _ (JObj fields) = Right fields
asObject label _ = Left ("checked-companion: " ++ label ++ " must be an object")

asArray :: String -> JVal -> Either String [JVal]
asArray _ (JArr entries) = Right entries
asArray label _ = Left ("checked-companion: " ++ label ++ " must be an array")

checkKeys :: String -> [String] -> [(String, JVal)] -> Either String ()
checkKeys label expected fields =
  if map fst fields == expected
    then Right ()
    else Left ("checked-companion: " ++ label ++ " keys must be exactly " ++ show expected)

fieldValue :: String -> String -> [(String, JVal)] -> Either String JVal
fieldValue label key fields =
  case lookup key fields of
    Just value -> Right value
    Nothing -> Left ("checked-companion: " ++ label ++ " is missing \"" ++ key ++ "\"")

stringField :: String -> String -> [(String, JVal)] -> Either String String
stringField label key fields = do
  value <- fieldValue label key fields
  case value of
    JStr text -> Right text
    _ -> Left ("checked-companion: " ++ label ++ " \"" ++ key ++ "\" must be a string")

-- ------------------------------------------------------------ names

-- | The supplied @.c@ path must be a plain name in the current
-- directory: no separators, no traversal, a single @.c@ extension.
validateSupplied :: FilePath -> Either String ()
validateSupplied supplied
  | isCSourceName supplied = Right ()
  | otherwise = Left "checked-companion: supplied source must be a plain .c basename in the current directory"

isCSourceName :: String -> Bool
isCSourceName name = isPlainName name && hasSuffixStr ".c" name && length name > 2

isHeaderName :: String -> Bool
isHeaderName name = isPlainName name && hasSuffixStr ".h" name && length name > 2

isImageName :: String -> Bool
isImageName name =
  isPlainName name
    && ((hasSuffixStr ".dylib" name && length name > 6)
          || (hasSuffixStr ".so" name && length name > 3))

validSourceName :: String -> Bool
validSourceName name = isCSourceName name || isHeaderName name

-- | Plain basename: bounded length, basename charset only (no path
-- separator can occur), alphanumeric first character, never @.@/@..@.
isPlainName :: String -> Bool
isPlainName [] = False
isPlainName name@(first : _)
  | name == "." || name == ".." = False
  | length name > 255 = False
  | not (isAlphaNumChar first) = False
  | otherwise = all (\c -> isAlphaNumChar c || c == '_' || c == '-' || c == '.') name

isAlphaNumChar :: Char -> Bool
isAlphaNumChar c =
  (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

isLowerHex64 :: String -> Bool
isLowerHex64 text =
  length text == 64 && all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) text

hasSuffixStr :: String -> String -> Bool
hasSuffixStr suffix text = suffix == drop (length text - length suffix) text

-- ------------------------------------------------------------ symbols

-- | Strict C identifier: @[A-Za-z_][A-Za-z0-9_]*@, bounded length.
isStrictIdent :: String -> Bool
isStrictIdent [] = False
isStrictIdent (first : rest) =
  length (first : rest) <= 255
    && (isAlphaNumChar first || first == '_')
    && first `notElem` "0123456789"
    && all (\c -> isAlphaNumChar c || c == '_') rest

-- | Allowed ABI, in exact canonical comma/@->@ syntax with no
-- spaces (every token must match exactly, so spaces, empty
-- parameters from leading/trailing/doubled commas, a second
-- @->@, and mixed @void@ forms all refuse):
--
-- * the canonical zero-parameter @void->void@ (the sole @void@
--   parameter token denotes zero parameters), and the sole nullary
--   value shape @void->int64@ (exact text only; no other nullary
--   result admits);
-- * 1..8 parameters from @int8,int16,int32,int64@ plus the
--   pointer-sized lanes @intptr@/@uintptr@ and a @void@ result,
--   e.g. @int64,int32->void@ or @intptr->void@ (the unchanged
--   void-result grammar; unsigned tokens, pointer lanes toward
--   any non-void result, and 9..10 parameters refuse here);
-- * the distinct value-result grammar: 1..10 parameters drawn
--   from @int8,int16,int32,int64,uint8,uint16,uint32@ and a single
--   result drawn from that same seven-token set, e.g. ten
--   @uint8@ parameters @->uint8@ or the mixed-width
--   @int64,uint32,int64,int64->int64@.  A @uint64@ lane and a @void@
--   result refuse in this grammar.
-- * the pinned @uint8*->uint8@ byte and @void**->uint8@ identity calls (exactly
--   those parameter texts and that result; no other pointer
--   spelling, width, or result is admitted).
--
-- Admission here is shape-only over provisioned index data: no
-- fixture or symbol name is matched.  Each pinned pointer
-- family in the provisioned Nix allowlist is enforced name-free over
-- that data (counted by shape text at Nix provisioning time), and
-- exact staged-byte hashes gate binding selection upstream.
validSignature :: String -> Bool
validSignature signature =
  case splitOnce "->" signature of
    Nothing -> False
    Just (paramsPart, resultPart)
      | paramsPart `elem` ["uint8*", "void**"] && resultPart == "uint8" -> True
      | resultPart == "void" ->
          paramsPart == "void"
            || validParams 8 voidResultParams (splitOnChar ',' paramsPart)
      | paramsPart == "void" && resultPart == "int64" -> True
      | resultPart `elem` valueLanes ->
          validParams 10 valueLanes (splitOnChar ',' paramsPart)
      | otherwise -> False
  where
    validParams maxArity allowed params =
      length params >= 1
        && length params <= maxArity
        && all (`elem` allowed) params
    voidResultParams = ["int8", "int16", "int32", "int64", "intptr", "uintptr"]
    valueLanes = ["int8", "int16", "int32", "int64", "uint8", "uint16", "uint32"]

splitOnce :: String -> String -> Maybe (String, String)
splitOnce pat = go []
  where
    go acc input
      | pat `isPrefixStr` input = Just (reverse acc, drop (length pat) input)
      | otherwise =
          case input of
            [] -> Nothing
            (c : rest) -> go (c : acc) rest

isPrefixStr :: String -> String -> Bool
isPrefixStr [] _ = True
isPrefixStr _ [] = False
isPrefixStr (c : cs) (d : ds) = c == d && isPrefixStr cs ds

splitOnChar :: Char -> String -> [String]
splitOnChar sep text =
  case breakOnChar sep text of
    (chunk, []) -> [chunk]
    (chunk, _ : rest) -> chunk : splitOnChar sep rest

breakOnChar :: Char -> String -> (String, String)
breakOnChar sep = go []
  where
    go acc [] = (reverse acc, [])
    go acc (c : rest)
      | c == sep = (reverse acc, c : rest)
      | otherwise = go (c : acc) rest
