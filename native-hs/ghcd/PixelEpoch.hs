-- SPDX-License-Identifier: Apache-2.0
-- | Warm-daemon epoch guard for the Pixel @--daemon@ lane
-- (INV-COMP-008, broker epoch @GHC_JVM_PIXEL_EPOCH@).
--
-- The Python broker (@scripts/pixel_daemon.py@) owns the cross-process
-- epoch: it full-rehashes every pinned asset with SHA-256 before
-- launch and again on drift suspicion, and binds each worker to
-- @GHC_JVM_PIXEL_EPOCH@ (64 lowercase hex). 'PixelEpoch' is the
-- Haskell-side independent guard on top of that rehash: the daemon
-- calls 'capturePixelEpoch' once after its validated boot preload and
-- 'checkPixelEpoch' before serving each request. Any drift -- a
-- changed executable, boot jar, producer sidecar, RTS class tree,
-- bcprov jar, native or license tree, libdir binding, or role
-- environment path -- is an 'IOException', so the caller aborts the
-- worker instead of serving stale bytecode. The constructor is
-- hidden: only 'capturePixelEpoch' mints an epoch.
--
-- Note [Pixel epoch bindings]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Roles, in fixed order: the canonical running executable; the
-- installed production boot jar (env @GHC_JVM_PRODUCTION_BOOT_JAR@,
-- else @ROOT/boot.jar@) plus its @.producer-sha256@ sidecar when
-- present; the RTS class tree (@GHC_JVM_RTS_CLASSES@, else
-- @ROOT/rts-classes@); the bcprov jar (@GHC_JVM_BCPROV_JAR@, else
-- @ROOT/deps/bcprov-jdk18on-1.83.jar@); the native tree
-- (@GHC_JVM_NATIVE_DIR@, else @ROOT/nativedir@); the licenses tree
-- (@GHC_JVM_LICENSES_DIR@, else @ROOT/licenses@); and the libdir
-- binding (@GHC_JVM_GHC_LIBDIR@, else @ROOT/lib@, else absent --
-- the one optional role). @ROOT@ is derived from the executable
-- exactly as in 'GHC.Driver.InstalledLayout' (@PREFIX/bin@ ->
-- @PREFIX/libexec/ghc-jvm@ when that directory exists). Empty
-- environment values count as unset. Environment-provided role
-- paths must be absolute.
--
-- Every guarded regular file is hashed once at capture with the OS
-- SHA-256 via 'PkgCasHash.sha256Checked' (no hand-written crypto);
-- only the 32-byte digest is retained, never the bytes. Per entry
-- the capture also records @lstat@ identity (device, inode, size,
-- high-resolution mtime and ctime) and, for symbolic links,
-- the target string plus followed identity. Trees record every
-- entry sorted by relative path (the libdir role records only the
-- binding, @settings@, and @package.conf.d@ names -- the pinned
-- oracle libdir tree itself is the broker's rehash domain, and the
-- one permitted symbolic link is the libdir root, mirroring
-- 'GHC.Driver.InstalledLayout'). No other root or entry may be a
-- symbolic link to authority: a link is pinned by its target string
-- and never descended, so swapping a file for a link to identical
-- bytes is drift. Special files (FIFO/device/socket) refuse capture.
--
-- 'checkPixelEpoch' first re-resolves every role path from the
-- current environment and compares against the captured snapshot,
-- then re-walks each tree. Unchanged metadata passes without
-- rehashing (the broker separately rehashes all bytes per request);
-- any metadata change forces an exact rehash whose digest must
-- match the captured one, so same-size same-second edits cannot
-- slip the fast path (the timestamps carry sub-second
-- resolution). Extra files, missing paths, kind or target changes,
-- a producer sidecar appearing or vanishing, and environment drift
-- all fail closed. The broker supplies the composite epoch fingerprint.
module PixelEpoch (PixelEpoch, capturePixelEpoch, checkPixelEpoch) where

import Control.Exception (IOException, try)
import Control.Monad (forM)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.List (sortBy)
import Data.Ord (comparing)
import PkgCasHash (sha256Checked, toHexLower)
import System.Directory (canonicalizePath, listDirectory, makeAbsolute)
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath ((</>), isAbsolute, normalise, takeDirectory, takeFileName)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files
  ( FileStatus, readSymbolicLink
  , deviceID
  , fileID
  , fileSize
  , getFileStatus
  , getSymbolicLinkStatus
  , isDirectory
  , isRegularFile
  , isSymbolicLink
  , modificationTimeHiRes
  , statusChangeTimeHiRes
  )

-- ------------------------------------------------------------ types

-- | One captured epoch binding. Abstract: minted only by
-- 'capturePixelEpoch'. See Note [Pixel epoch bindings].
data PixelEpoch = PixelEpoch
  { peEpochEnv :: !(Maybe String)
  , peEnv :: ![(String, Maybe String)]
  , peRoles :: ![RoleBinding]
  }

data RoleBinding = RoleBinding
  { rbRole :: !String
  , rbPath :: !FilePath
  , rbPresent :: !Bool
  , rbEntries :: ![Entry]
  }

data EntryKind
  = KindFile
  | KindDir
  | KindLink !String !(Maybe Meta)
  deriving (Eq, Show)

data Entry = Entry
  { enRel :: !FilePath
  , enKind :: !EntryKind
  , enMeta :: !Meta
  , enDigest :: !(Maybe B.ByteString)
  , enNames :: ![String]
  }

-- | Device/inode are kept as their canonical 'show' rendering:
-- equality is all the guard needs, and this avoids depending on
-- the platform integral instance surface of @CDev@/@CIno@.
data Meta = Meta
  { mDev :: !String
  , mIno :: !String
  , mSize :: !Integer
  , mMtime :: !Rational
  , mCtime :: !Rational
  } deriving (Eq, Show)

maxFileBytes :: Integer
maxFileBytes = 1073741824

maxEntries :: Int
maxEntries = 100000

maxProducerBytes :: Integer
maxProducerBytes = 1048576

roleEnvVars :: [String]
roleEnvVars =
  [ "GHC_JVM_GHC_LIBDIR"
  , "GHC_JVM_PRODUCTION_BOOT_JAR"
  , "GHC_JVM_RTS_CLASSES"
  , "GHC_JVM_BCPROV_JAR"
  , "GHC_JVM_NATIVE_DIR"
  , "GHC_JVM_LICENSES_DIR"
  ]

epochEnvVar :: String
epochEnvVar = "GHC_JVM_PIXEL_EPOCH"

bcprovRel :: FilePath
bcprovRel = "deps" </> "bcprov-jdk18on-1.83.jar"

-- ------------------------------------------------------------ public

-- | Capture the epoch bindings from the current environment and
-- filesystem. Throws 'IOException' (fail closed) when a required
-- role path cannot be resolved, a path is relative, missing, of the
-- wrong kind, a forbidden symbolic link, oversize, or changed while
-- being hashed, or when @GHC_JVM_PIXEL_EPOCH@ is present but not 64
-- lowercase hex.
capturePixelEpoch :: IO PixelEpoch
capturePixelEpoch = do
  exeRaw <- getExecutablePath
  exe <- if null exeRaw
           then throwPixel "empty executable path"
           else canonicalAbs exeRaw
  root <- installedRoot exe
  envSnap <- forM roleEnvVars $ \name -> do
    value <- lookupEnv name
    pure (name, nonEmpty value)
  epochEnv <- nonEmpty <$> lookupEnv epochEnvVar
  case epochEnv of
    Just value
      | not (isLowerHex64 value) -> throwPixel (epochEnvVar ++ " is not 64 lowercase hex")
    _ -> pure ()
  roles <- resolveRoles exe root envSnap
  bindings <- mapM captureRole roles
  verifyProducer bindings
  pure PixelEpoch
    { peEpochEnv = epochEnv
    , peEnv = envSnap
    , peRoles = bindings
    }

-- | Re-validate every captured binding against the current
-- environment and filesystem. Unchanged metadata passes without
-- rehashing; changed metadata forces an exact rehash. Throws
-- 'IOException' on any drift; the daemon must then abort the worker
-- rather than serve the request. Never succeeds on a partial walk.
checkPixelEpoch :: PixelEpoch -> IO ()
checkPixelEpoch epoch = do
  exeRaw <- getExecutablePath
  exe <- if null exeRaw
           then throwPixel "empty executable path"
           else canonicalAbs exeRaw
  root <- installedRoot exe
  envNow <- forM roleEnvVars $ \name -> do
    value <- lookupEnv name
    pure (name, nonEmpty value)
  if envNow == peEnv epoch
    then pure ()
    else throwPixel "role environment drift"
  epochNow <- nonEmpty <$> lookupEnv epochEnvVar
  if epochNow == peEpochEnv epoch
    then pure ()
    else throwPixel (epochEnvVar ++ " drift")
  roles <- resolveRoles exe root envNow
  -- Presence of the two optional roles (producer sidecar, libdir)
  -- is compared per role in 'checkRolePair'; every resolved path and
  -- the role order itself must match exactly.
  if [rolePath r | r <- roles] == [rbPath r | r <- peRoles epoch]
       && [roleName r | r <- roles] == [rbRole r | r <- peRoles epoch]
    then pure ()
    else throwPixel "resolved role path drift"
  mapM_ checkRolePair (zip (peRoles epoch) roles)

-- ------------------------------------------------------------ roles

data RoleKind = RoleFile | RoleTree | RoleProducer | RoleLibdir

data RoleSpec = RoleSpec
  { roleName :: !String
  , rolePath :: !FilePath
  , roleKind :: RoleKind
  }

nonEmpty :: Maybe String -> Maybe String
nonEmpty Nothing = Nothing
nonEmpty (Just "") = Nothing
nonEmpty (Just value) = Just value

isLowerHex :: Char -> Bool
isLowerHex c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

isLowerHex64 :: String -> Bool
isLowerHex64 value = length value == 64 && all isLowerHex value

envValue :: [(String, Maybe String)] -> String -> Maybe String
envValue [] _ = Nothing
envValue ((name, value) : rest) wanted
  | name == wanted = value
  | otherwise = envValue rest wanted

-- | The installed root for a canonical executable in @PREFIX/bin@,
-- or 'Nothing' when there is none. A present-but-wrong root throws,
-- exactly as an uninspectable marker refuses the dev default in
-- 'GHC.Driver.InstalledLayout'.
installedRoot :: FilePath -> IO (Maybe FilePath)
installedRoot exe
  | takeFileName (takeDirectory exe) /= "bin" = pure Nothing
  | otherwise = do
      let prefix = takeDirectory (takeDirectory exe)
          root = prefix </> "libexec" </> "ghc-jvm"
      probed <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
      case probed of
        Left err
          | isDoesNotExistError err -> pure Nothing
          | otherwise -> throwPixel ("cannot inspect installation root: " ++ show err)
        Right status
          | isSymbolicLink status ->
              throwPixel ("installation root is a symbolic link: " ++ root)
          | not (isDirectory status) ->
              throwPixel ("installation root is not a directory: " ++ root)
          | otherwise -> pure (Just root)

requiredRole :: [(String, Maybe String)] -> Maybe FilePath -> String -> FilePath -> String -> IO FilePath
requiredRole envSnap root envName rootRel roleName = case envValue envSnap envName of
  Just path -> absoluteRole roleName path
  Nothing -> case root of
    Just rootPath -> pure (rootPath </> rootRel)
    Nothing -> throwPixel ("role " ++ roleName ++ " has no path: " ++ envName
                             ++ " unset and no installed root")

absoluteRole :: String -> FilePath -> IO FilePath
absoluteRole roleName path
  | isAbsolute path = pure (normalise path)
  | otherwise = throwPixel ("role " ++ roleName ++ " path is not absolute: " ++ path)

resolveRoles :: FilePath -> Maybe FilePath -> [(String, Maybe String)] -> IO [RoleSpec]
resolveRoles exe root envSnap = do
  boot <- requiredRole envSnap root "GHC_JVM_PRODUCTION_BOOT_JAR" "boot.jar" "production-boot-jar"
  rts <- requiredRole envSnap root "GHC_JVM_RTS_CLASSES" "rts-classes" "rts-classes"
  bcprov <- requiredRole envSnap root "GHC_JVM_BCPROV_JAR" bcprovRel "bcprov-jar"
  native <- requiredRole envSnap root "GHC_JVM_NATIVE_DIR" "nativedir" "native-dir"
  licenses <- requiredRole envSnap root "GHC_JVM_LICENSES_DIR" "licenses" "licenses-dir"
  let libdir = case envValue envSnap "GHC_JVM_GHC_LIBDIR" of
        Just path -> Just path
        Nothing -> (</> "lib") <$> root
  libdirPath <- case libdir of
    Nothing -> pure ""
    Just path -> absoluteRole "ghc-libdir" path
  pure
    [ RoleSpec "executable" exe RoleFile
    , RoleSpec "production-boot-jar" boot RoleFile
    , RoleSpec "production-boot-producer" (boot ++ ".producer-sha256") RoleProducer
    , RoleSpec "rts-classes" rts RoleTree
    , RoleSpec "bcprov-jar" bcprov RoleFile
    , RoleSpec "native-dir" native RoleTree
    , RoleSpec "licenses-dir" licenses RoleTree
    , RoleSpec "ghc-libdir" libdirPath RoleLibdir
    ]

-- ------------------------------------------------------------ capture

captureRole :: RoleSpec -> IO RoleBinding
captureRole spec = case roleKind spec of
  RoleFile -> do
    entry <- captureFileEntry (roleName spec) "." (rolePath spec) True
    pure (RoleBinding (roleName spec) (rolePath spec) True [entry])
  RoleTree -> do
    entries <- captureTree (roleName spec) (rolePath spec) True
    pure (RoleBinding (roleName spec) (rolePath spec) True entries)
  RoleProducer -> captureProducer (rolePath spec)
  RoleLibdir
    | null (rolePath spec) ->
        pure (RoleBinding (roleName spec) "" False [])
    | otherwise -> do
        entries <- captureLibdir (rolePath spec) True
        pure (RoleBinding (roleName spec) (rolePath spec) True entries)

captureProducer :: FilePath -> IO RoleBinding
captureProducer path = do
  probed <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case probed of
    Left err
      | isDoesNotExistError err ->
          pure (RoleBinding "production-boot-producer" path False [])
      | otherwise -> throwPixel ("cannot inspect producer sidecar " ++ path ++ ": " ++ show err)
    Right status
      | isSymbolicLink status ->
          throwPixel ("production-boot-producer: sidecar is a symbolic link: " ++ path)
      | not (isRegularFile status) ->
          throwPixel ("production-boot-producer: sidecar is not a regular file: " ++ path)
      | otherwise -> do
          meta <- metaOf "production-boot-producer" path status
          bytes <- readCheckedBytes "production-boot-producer" path status maxProducerBytes
          digest <- checkedDigest "production-boot-producer" bytes
          pure (RoleBinding "production-boot-producer" path True
                  [Entry "." KindFile meta (Just digest) []])

-- Match the three LF-terminated lines written by production_boot_jar.sh.
-- Comparing the complete digest also binds both recorded hashes to the
-- exact binary and archive we just opened. Combined Pixel archives do
-- not have a producer sidecar. The broker verifies their exact union.
verifyProducer :: [RoleBinding] -> IO ()
verifyProducer bindings = case binding "production-boot-producer" of
  Just producer | not (rbPresent producer) -> pure ()
  _ -> do
    exe <- digestOf "executable"
    boot <- digestOf "production-boot-jar"
    actual <- digestOf "production-boot-producer"
    expected <- checkedDigest "expected producer" $ BC.pack $ unlines
      ["ghc-jvm-link=3", "exe_sha256=" ++ toHexLower exe, "jar_sha256=" ++ toHexLower boot]
    if actual == expected then pure () else throwPixel "producer does not match compiler and boot"
  where
    binding name = lookup name [(rbRole b, b) | b <- bindings]
    digestOf name = case rbEntries <$> binding name of
      Just [entry] | Just digest <- enDigest entry -> pure digest
      _ -> throwPixel ("missing digest for " ++ name)

captureFileEntry :: String -> FilePath -> FilePath -> Bool -> IO Entry
captureFileEntry label rel path hashIt = do
  status <- lstatOrThrow label path
  if isSymbolicLink status
    then throwPixel (label ++ ": file role is a symbolic link: " ++ path)
    else
      if not (isRegularFile status)
        then throwPixel (label ++ ": not a regular file: " ++ path)
        else do
          meta <- metaOf label path status
          digest <- if hashIt
                      then Just <$> hashRegular label path status
                      else pure Nothing
          pure (Entry rel KindFile meta digest [])

captureTree :: String -> FilePath -> Bool -> IO [Entry]
captureTree label root hashIt = do
  status <- lstatOrThrow label root
  if isSymbolicLink status
    then throwPixel (label ++ ": tree root is a symbolic link: " ++ root)
    else
      if not (isDirectory status)
        then throwPixel (label ++ ": tree root is not a directory: " ++ root)
        else do
          rootMeta <- metaOf label root status
          children <- walkChildren label hashIt "." root
          let entries = Entry "." KindDir rootMeta Nothing [] : children
          if length entries > maxEntries
            then throwPixel (label ++ ": tree exceeds entry bound at " ++ root)
            else pure (sortByRel entries)

walkChildren :: String -> Bool -> FilePath -> FilePath -> IO [Entry]
walkChildren label hashIt rel dir = do
  listed <- try (listDirectory dir) :: IO (Either IOException [String])
  names <- case listed of
    Left err -> throwPixel (label ++ ": cannot list " ++ dir ++ ": " ++ show err)
    Right ns -> pure (sortStrings ns)
  concat <$> mapM (walkEntry label hashIt rel dir) names

walkEntry :: String -> Bool -> FilePath -> FilePath -> String -> IO [Entry]
walkEntry label hashIt parentRel dir name = do
  let path = dir </> name
      rel = if parentRel == "." then name else parentRel </> name
  status <- lstatOrThrow label path
  if isSymbolicLink status
    then do
      entry <- linkEntry label rel path status
      pure [entry]
    else
      if isDirectory status
        then do
          meta <- metaOf label path status
          rest <- walkChildren label hashIt rel path
          pure (Entry rel KindDir meta Nothing [] : rest)
        else
          if isRegularFile status
            then do
              entry <- captureFileEntry label rel path hashIt
              pure [entry]
            else throwPixel (label ++ ": special file in tree: " ++ path)

linkEntry :: String -> FilePath -> FilePath -> FileStatus -> IO Entry
linkEntry label rel path status = do
  meta <- metaOf label path status
  targetRes <- try (readSymbolicLink path) :: IO (Either IOException FilePath)
  target <- case targetRes of
    Left err -> throwPixel (label ++ ": cannot read link " ++ path ++ ": " ++ show err)
    Right target -> pure target
  followedRes <- try (getFileStatus path) :: IO (Either IOException FileStatus)
  followed <- case followedRes of
    Left err
      | isDoesNotExistError err -> pure Nothing
      | otherwise -> throwPixel (label ++ ": cannot stat link target " ++ path ++ ": " ++ show err)
    Right followedStatus -> Just <$> metaOf label path followedStatus
  pure (Entry rel (KindLink target followed) meta Nothing [])

captureLibdir :: FilePath -> Bool -> IO [Entry]
captureLibdir root hashIt = do
  status <- lstatOrThrow "ghc-libdir" root
  rootEntry <- if isSymbolicLink status
                 then do
                   followedRes <- try (getFileStatus root) :: IO (Either IOException FileStatus)
                   case followedRes of
                     Right followedStatus | isDirectory followedStatus -> do
                       entry <- linkEntry "ghc-libdir" "." root status
                       pure entry
                     _ -> throwPixel ("ghc-libdir: root link does not resolve to a directory: " ++ root)
                 else
                   if isDirectory status
                     then do
                       meta <- metaOf "ghc-libdir" root status
                       pure (Entry "." KindDir meta Nothing [])
                     else throwPixel ("ghc-libdir: root is not a directory: " ++ root)
  settings <- captureFileEntry "ghc-libdir" "settings" (root </> "settings") hashIt
  pkgStatus <- lstatOrThrow "ghc-libdir" (root </> "package.conf.d")
  pkgEntry <- pkgEntryOf pkgStatus
  pure [rootEntry, settings, pkgEntry]
  where
    pkgEntryOf pkgSt = do
      meta <- metaOf "ghc-libdir" (root </> "package.conf.d") pkgSt
      kind <- if isSymbolicLink pkgSt
                then do
                  targetRes <- try (readSymbolicLink (root </> "package.conf.d"))
                    :: IO (Either IOException FilePath)
                  case targetRes of
                    Left err -> throwPixel ("ghc-libdir: cannot read package.conf.d link: " ++ show err)
                    Right target -> do
                      followedRes <- try (getFileStatus (root </> "package.conf.d"))
                        :: IO (Either IOException FileStatus)
                      followed <- case followedRes of
                        Right followedStatus | isDirectory followedStatus ->
                          Just <$> metaOf "ghc-libdir" (root </> "package.conf.d") followedStatus
                        _ -> throwPixel "ghc-libdir: package.conf.d link does not resolve to a directory"
                      pure (KindLink target followed)
                else
                  if isDirectory pkgSt
                    then pure KindDir
                    else throwPixel ("ghc-libdir: package.conf.d is not a directory: "
                                       ++ (root </> "package.conf.d"))
      names <- sortedDirNames "ghc-libdir" (root </> "package.conf.d")
      pure (Entry "package.conf.d" kind meta Nothing names)

-- ------------------------------------------------------------ check

-- | Directory/link metadata strictness. The libdir binding is the
-- one place where directory metadata churns under legitimate
-- compiler use, so it compares device+inode identity only; every
-- other role compares full metadata.
data DirStrict = StrictDirs | IdentityDirs

checkRolePair :: (RoleBinding, RoleSpec) -> IO ()
checkRolePair (bound, spec) = case roleKind spec of
  RoleFile -> do
    fresh <- captureFileEntry (roleName spec) "." (rolePath spec) False
    checkEntries (roleName spec) (rolePath spec) StrictDirs (rbEntries bound) [fresh]
  RoleTree -> do
    fresh <- captureTree (roleName spec) (rolePath spec) False
    checkEntries (roleName spec) (rolePath spec) StrictDirs (rbEntries bound) fresh
  RoleProducer -> checkProducer bound (rolePath spec)
  RoleLibdir
    | null (rolePath spec) ->
        if rbPresent bound
          then throwPixel "ghc-libdir: binding appeared after capture"
          else pure ()
    | not (rbPresent bound) ->
        throwPixel "ghc-libdir: binding vanished after capture"
    | otherwise -> do
        fresh <- captureLibdir (rolePath spec) False
        checkEntries "ghc-libdir" (rolePath spec) IdentityDirs (rbEntries bound) fresh

checkProducer :: RoleBinding -> FilePath -> IO ()
checkProducer bound path = do
  probed <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case probed of
    Left err
      | isDoesNotExistError err ->
          if rbPresent bound
            then throwPixel ("production-boot-producer: sidecar vanished: " ++ path)
            else pure ()
      | otherwise ->
          throwPixel ("production-boot-producer: cannot inspect " ++ path ++ ": " ++ show err)
    Right _status
      | not (rbPresent bound) ->
          throwPixel ("production-boot-producer: sidecar appeared after capture: " ++ path)
      | otherwise -> do
          fresh <- captureFileEntry "production-boot-producer" "." path False
          checkEntries "production-boot-producer" path StrictDirs (rbEntries bound) [fresh]

checkEntries :: String -> FilePath -> DirStrict -> [Entry] -> [Entry] -> IO ()
checkEntries label root mode captured fresh
  | [enRel e | e <- captured] /= [enRel e | e <- fresh] =
      throwPixel (label ++ ": entry set drift under " ++ root)
  | otherwise = mapM_ (checkEntry label root mode) (zip captured fresh)

checkEntry :: String -> FilePath -> DirStrict -> (Entry, Entry) -> IO ()
checkEntry label root mode (cap, fresh)
  | enNames cap /= enNames fresh =
      throwPixel (label ++ ": directory names drift at " ++ full)
  | otherwise = case (enKind cap, enKind fresh) of
      (KindFile, KindFile) -> checkFile cap fresh
      (KindDir, KindDir) ->
        if dirMetaOk mode (enMeta cap) (enMeta fresh)
          then pure ()
          else throwPixel (label ++ ": directory metadata drift at " ++ full)
      (KindLink targetCap followedCap, KindLink targetFresh followedFresh) ->
        if targetCap /= targetFresh
          then throwPixel (label ++ ": symbolic link target drift at " ++ full)
          else
            if dirMetaOk mode (enMeta cap) (enMeta fresh)
                 && followedOk mode followedCap followedFresh
              then pure ()
              else throwPixel (label ++ ": symbolic link metadata drift at " ++ full)
      _ -> throwPixel (label ++ ": entry kind drift at " ++ full)
  where
    full = if enRel cap == "." then root else root </> enRel cap
    checkFile capE freshE
      | enMeta capE == enMeta freshE = pure ()
      | otherwise = do
          status <- lstatOrThrow label full
          digest <- hashRegular label full status
          if enDigest capE == Just digest
            then pure ()
            else throwPixel (label ++ ": file content drift at " ++ full)

dirMetaOk :: DirStrict -> Meta -> Meta -> Bool
dirMetaOk StrictDirs a b = a == b
dirMetaOk IdentityDirs a b = mDev a == mDev b && mIno a == mIno b

followedOk :: DirStrict -> Maybe Meta -> Maybe Meta -> Bool
followedOk _ Nothing Nothing = True
followedOk mode (Just a) (Just b) = dirMetaOk mode a b
followedOk _ _ _ = False

-- ------------------------------------------------------------ helpers

throwPixel :: String -> IO a
throwPixel msg = ioError (userError ("pixel-epoch: " ++ msg))

canonicalAbs :: FilePath -> IO FilePath
canonicalAbs raw = do
  absolute <- makeAbsolute raw
  resolved <- try (canonicalizePath absolute) :: IO (Either IOException FilePath)
  case resolved of
    Left err -> throwPixel ("cannot resolve path " ++ absolute ++ ": " ++ show err)
    Right path -> pure (normalise path)

lstatOrThrow :: String -> FilePath -> IO FileStatus
lstatOrThrow label path = do
  probed <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case probed of
    Left err
      | isDoesNotExistError err -> throwPixel (label ++ ": missing path: " ++ path)
      | otherwise -> throwPixel (label ++ ": cannot inspect " ++ path ++ ": " ++ show err)
    Right status -> pure status

metaOf :: String -> FilePath -> FileStatus -> IO Meta
metaOf _label _path status =
  pure Meta
    { mDev = show (deviceID status)
    , mIno = show (fileID status)
    , mSize = fromIntegral (fileSize status)
    , mMtime = toRational (modificationTimeHiRes status)
    , mCtime = toRational (statusChangeTimeHiRes status)
    }

-- | Read one regular file's bytes with identity pinned around the
-- read: the pre-read status bounds the size, the byte count must
-- match it exactly, and the post-read @lstat@ metadata must equal
-- the pre-read metadata. Bytes are transient; callers retain only
-- the digest.
readCheckedBytes :: String -> FilePath -> FileStatus -> Integer -> IO B.ByteString
readCheckedBytes label path status bound = do
  before <- metaOf label path status
  if mSize before > bound
    then throwPixel (label ++ ": file exceeds size bound: " ++ path)
    else do
      readRes <- try (B.readFile path) :: IO (Either IOException B.ByteString)
      bytes <- case readRes of
        Left err -> throwPixel (label ++ ": cannot read " ++ path ++ ": " ++ show err)
        Right bs -> pure bs
      if fromIntegral (B.length bytes) /= mSize before
        then throwPixel (label ++ ": file changed size during read: " ++ path)
        else do
          afterStatus <- lstatOrThrow label path
          after <- metaOf label path afterStatus
          if after == before
            then pure bytes
            else throwPixel (label ++ ": file changed during read: " ++ path)

checkedDigest :: String -> B.ByteString -> IO B.ByteString
checkedDigest label bytes = case sha256Checked bytes of
  Just digest -> pure digest
  Nothing -> throwPixel (label ++ ": file exceeds checked SHA-256 domain")

hashRegular :: String -> FilePath -> FileStatus -> IO B.ByteString
hashRegular label path status = do
  bytes <- readCheckedBytes label path status maxFileBytes
  checkedDigest label bytes

sortedDirNames :: String -> FilePath -> IO [String]
sortedDirNames label dir = do
  listed <- try (listDirectory dir) :: IO (Either IOException [String])
  case listed of
    Left err -> throwPixel (label ++ ": cannot list " ++ dir ++ ": " ++ show err)
    Right names -> pure (sortStrings names)

sortStrings :: [String] -> [String]
sortStrings = sortBy compare

sortByRel :: [Entry] -> [Entry]
sortByRel = sortBy (comparing enRel)
