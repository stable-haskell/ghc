-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Installed-layout environment defaults for the unified @ghc@
-- binary. When (and only when) the running executable sits in a real
-- installed prefix -- @PREFIX/bin/@ with a real @PREFIX/bin/ghc@ and
-- an adjacent @PREFIX/libexec/ghc-jvm@ tree -- supply the production
-- asset locations as defaults for the environment variables the jar
-- lane already consumes. A development build (no such adjacent tree)
-- is a no-op, so callers may invoke 'configureInstalledLayout'
-- unconditionally at startup.
module GHC.Driver.InstalledLayout
  ( configureInstalledLayout
  , configureInstalledLayoutAt
  , configureInstalledLayoutRoot
  , configureInstalledLayoutRootAt
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_)
import Data.List (intercalate)
import System.Directory (canonicalizePath, listDirectory, makeAbsolute)
import System.Posix.Files (FileStatus, getFileStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, fileSize)
import System.Environment (getExecutablePath, lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>), normalise, takeDirectory, takeFileName)
import System.IO.Error (isDoesNotExistError)

-- Note [Installed layout detection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The only prefix consulted is the one derived from the executable
-- itself: 'configureInstalledLayout' anchors on 'getExecutablePath'
-- (canonicalised when it exists, lexically normalised otherwise),
-- and 'configureInstalledLayoutAt' takes that executable path as its
-- argument for tests. The executable must sit directly in a @bin@
-- directory; @PREFIX@ is its parent. An absent
-- @PREFIX/libexec/ghc-jvm@ root is a development build and succeeds
-- as a no-op -- but only a proven absence: when the marker root (or
-- its @libexec@ parent, or the executable itself) exists yet cannot
-- be inspected, detection fails closed with an exact report instead
-- of silently taking the development default. A present root is an
-- installed layout and must be complete -- @PREFIX/bin/ghc@ a real
-- regular file, a non-empty @lib/settings@, a real package database
-- @lib/package.conf.d@ (a non-empty directory), a non-empty
-- @boot.jar@, @rts-classes/ghcjvm/rts/JarMain.class@, a non-empty
-- @deps/bcprov-jdk18on-1.83.jar@, a non-empty
-- @nativedir/native.json@, and a non-empty @licenses/@ tree --
-- mirroring the gates in @scripts/install_unified.sh@. The one
-- permitted symbolic link is @lib@ itself (the installer links the
-- pinned oracle libdir there, and @package.conf.d@ inside it is
-- followed); every other checked component -- the root, @bin/ghc@,
-- @boot.jar@, @rts-classes@, the bcprov jar, @nativedir@ and
-- @licenses@ -- must not be a symbolic link. Invoking the compiler
-- through a symbolic link to @bin/ghc@ stays supported: the
-- executable path is canonicalised first, so the link is resolved
-- before any component is judged. Validation completes before any
-- environment mutation, and a failure part-way through applying the
-- defaults rolls back every variable already set, so failure leaves
-- the environment untouched. On success each of the six @GHC_JVM_*@
-- variables is set only when unset or empty (consumers treat empty
-- as unset); an explicit value is always preserved. No subprocess,
-- wrapper, or ambient search path is consulted, and no asset bytes
-- are hashed here -- content pinning stays with the downstream
-- snapshot validation that already owns it.
-- 'configureInstalledLayoutRootAt' additionally reports the validated
-- root ('Just') versus no installed layout ('Nothing'), for callers
-- that bind installed-only defaults (the production boot companion
-- in @exe:ghc@).

envLibdir, envBootJar, envRtsClasses, envBcprovJar, envNativeDir,
  envLicensesDir :: String
envLibdir = "GHC_JVM_GHC_LIBDIR"
envBootJar = "GHC_JVM_PRODUCTION_BOOT_JAR"
envRtsClasses = "GHC_JVM_RTS_CLASSES"
envBcprovJar = "GHC_JVM_BCPROV_JAR"
envNativeDir = "GHC_JVM_NATIVE_DIR"
envLicensesDir = "GHC_JVM_LICENSES_DIR"

-- | The environment variables bound to one installed root, in
-- report order.
installedEnv :: FilePath -> [(String, FilePath)]
installedEnv root =
  [ (envLibdir, root </> "lib")
  , (envBootJar, root </> "boot.jar")
  , (envRtsClasses, root </> "rts-classes")
  , (envBcprovJar, root </> "deps" </> "bcprov-jdk18on-1.83.jar")
  , (envNativeDir, root </> "nativedir")
  , (envLicensesDir, root </> "licenses")
  ]

-- | Bind installed defaults relative to this executable. See Note
-- [Installed layout detection]. A development build returns
-- @Right ()@ without touching the environment.
configureInstalledLayout :: IO (Either String ())
configureInstalledLayout = getExecutablePath >>= configureInstalledLayoutAt

-- | 'configureInstalledLayout' anchored at the given executable path
-- (the value 'getExecutablePath' would return). Fails closed with an
-- exact missing-path report, mutating nothing, when an installed
-- root is present but incomplete.
configureInstalledLayoutAt :: FilePath -> IO (Either String ())
configureInstalledLayoutAt rawExe = do
  located <- configureInstalledLayoutRootAt rawExe
  pure (const () <$> located)

-- | As 'configureInstalledLayout', but also reports the validated
-- installed root: @Right (Just root)@ for a complete installed
-- layout, @Right Nothing@ for a development build (no adjacent
-- root). Environment binding is identical.
configureInstalledLayoutRoot :: IO (Either String (Maybe FilePath))
configureInstalledLayoutRoot = getExecutablePath >>= configureInstalledLayoutRootAt

-- | 'configureInstalledLayoutRoot' anchored at the given executable
-- path. See Note [Installed layout detection].
configureInstalledLayoutRootAt :: FilePath -> IO (Either String (Maybe FilePath))
configureInstalledLayoutRootAt rawExe
  | null rawExe = pure (Left "installed-layout: empty executable path")
  | '\0' `elem` rawExe =
      pure (Left "installed-layout: NUL in executable path")
  | otherwise = do
      planned <- try plan :: IO (Either IOException (Either String
                        (Maybe FilePath)))
      case planned of
        Left err -> pure (Left ("installed-layout: " ++ show err))
        Right (Left msg) -> pure (Left msg)
        Right (Right Nothing) -> pure (Right Nothing)
        Right (Right (Just root)) -> do
          applied <- applyRoot root
          pure (fmap (const (Just root)) applied)
  where
    plan = do
      resolved <- resolveExe rawExe
      case resolved of
        Left msg -> pure (Left msg)
        Right exe
          | takeFileName (takeDirectory exe) /= "bin" ->
              pure (Right Nothing)
          | otherwise -> do
              let prefix = takeDirectory (takeDirectory exe)
                  root = prefix </> "libexec" </> "ghc-jvm"
              probe <- probeLink root
              case probe of
                PFail msg ->
                  pure (Left ("installed-layout: cannot inspect "
                              ++ "installation root " ++ root ++ ": " ++ msg))
                PAbsent -> do
                  -- Probe the parent unfollowed first: a dangling
                  -- @libexec@ symlink stats (followed) as absent yet
                  -- is a present, broken marker -- it must fail
                  -- closed exactly like a dangling root, never read
                  -- as a development build.
                  linkedParent <- probeLink (prefix </> "libexec")
                  case linkedParent of
                    PFail msg ->
                      pure (Left ("installed-layout: cannot inspect "
                                    ++ "installation root parent "
                                    ++ (prefix </> "libexec") ++ ": " ++ msg))
                    PAbsent -> pure (Right Nothing)
                    PStatus _ -> do
                      parent <- probeStat (prefix </> "libexec")
                      pure (case parent of
                              PFail msg ->
                                Left ("installed-layout: cannot inspect "
                                      ++ "installation root parent "
                                      ++ (prefix </> "libexec") ++ ": " ++ msg)
                              PStatus st | isDirectory st ->
                                Right Nothing
                              PAbsent ->
                                Left ("installed-layout: installation root "
                                      ++ "parent is a dangling symbolic "
                                      ++ "link: " ++ (prefix </> "libexec"))
                              _ ->
                                Left ("installed-layout: installation root "
                                      ++ "parent is not a directory: "
                                      ++ (prefix </> "libexec")))
                PStatus st
                  | isSymbolicLink st ->
                      pure (Left ("installed-layout: installation root "
                                  ++ "is a symbolic link: " ++ root))
                  | not (isDirectory st) ->
                      pure (Left ("installed-layout: installation root "
                                  ++ "is not a directory: " ++ root))
                  | otherwise -> do
                      missing <- validate prefix root
                      if null missing
                        then pure (Right (Just root))
                        else pure (Left ("installed-layout: incomplete "
                                         ++ "installed layout at " ++ root
                                         ++ ":\n"
                                         ++ intercalate "\n"
                                              (map ("  " ++) missing)))
    applyRoot root = do
      planned <- try (do pairs <- defaults root
                         saved <- forM pairs (\(name, _) -> lookupEnv name)
                         pure (pairs, saved))
        :: IO (Either IOException ([(String, String)], [Maybe String]))
      case planned of
        Left err -> pure (Left ("installed-layout: " ++ show err))
        Right (pairs, saved) -> do
          applied <- try (forM pairs (\(name, value) -> setEnv name value))
            :: IO (Either IOException [()])
          case applied of
            Right _ -> pure (Right ())
            Left err -> do
              _ <- try (forM_ (zip (map fst pairs) saved) restoreEnvVar)
                :: IO (Either IOException ())
              pure (Left ("installed-layout: " ++ show err))

-- | Restore one variable to its pre-application state: the exact
-- prior value, or unset when it was unset.
restoreEnvVar :: (String, Maybe String) -> IO ()
restoreEnvVar (name, Just value) = setEnv name value
restoreEnvVar (name, Nothing) = unsetEnv name

-- | Absolute executable path: canonicalised (symlinks resolved, as
-- 'getExecutablePath' callers elsewhere in this tree do) when the
-- path exists; when it is provably absent, its parent directory is
-- canonicalised when possible (the file name reattached) so a
-- missing @bin/ghc@ is still reported against its canonical
-- derived prefix, falling back to the lexically normalised
-- absolute path only when the parent cannot be canonicalised. An
-- existing path that cannot be inspected or canonicalised is an
-- error, never a silent lexical fallback.
resolveExe :: FilePath -> IO (Either String FilePath)
resolveExe raw = do
  absolute <- makeAbsolute raw
  probe <- probeLink absolute
  case probe of
    PFail msg ->
      pure (Left ("installed-layout: cannot inspect executable "
                  ++ absolute ++ ": " ++ msg))
    PAbsent -> do
      -- Canonicalise the parent directory when it exists so a
      -- missing executable staged under a symlinked directory
      -- (@/tmp@ vs @/private/tmp@ on Darwin, a Nix store alias)
      -- is still reported against its canonical prefix, exactly
      -- as an existing executable would be. A parent that cannot
      -- be canonicalised keeps the lexical path; the probes below
      -- still fail closed on it.
      parent <- try (canonicalizePath (takeDirectory absolute))
        :: IO (Either IOException FilePath)
      pure (Right (case parent of
                     Right dir -> normalise (dir </> takeFileName absolute)
                     Left _ -> normalise absolute))
    PStatus _ -> do
      resolved <- try (canonicalizePath absolute)
        :: IO (Either IOException FilePath)
      pure (either
              (\err -> Left ("installed-layout: cannot resolve executable "
                             ++ absolute ++ ": " ++ show err))
              Right resolved)

-- | Result of stat-ing one path: provably absent, present with its
-- 'FileStatus', or uninspectable for a reason other than absence.
-- Only the first may ever be read as "not there".
data Probe = PAbsent | PStatus FileStatus | PFail String

probeWith :: (FilePath -> IO FileStatus) -> FilePath -> IO Probe
probeWith get path = do
  probed <- try (get path) :: IO (Either IOException FileStatus)
  pure (case probed of
          Left err | isDoesNotExistError err -> PAbsent
                   | otherwise -> PFail (show err)
          Right status -> PStatus status)

-- | Followed status ('stat').
probeStat :: FilePath -> IO Probe
probeStat = probeWith getFileStatus

-- | Unfollowed status ('lstat'): the final component's own kind,
-- so a symbolic link is seen as a link even when its target exists.
probeLink :: FilePath -> IO Probe
probeLink = probeWith getSymbolicLinkStatus

inspectFail :: String -> FilePath -> String -> [String]
inspectFail label path msg =
  [label ++ ": cannot inspect: " ++ path ++ " (" ++ msg ++ ")"]

-- | Every required installed path that is missing or of the wrong
-- kind, in report order. Empty means the layout is complete.
validate :: FilePath -> FilePath -> IO [String]
validate prefix root = concat <$> sequence
  [ requireFile "installed-ghc" (prefix </> "bin" </> "ghc")
  , requireDirLinked envLibdir (root </> "lib")
  , requireNonEmpty envLibdir (root </> "lib" </> "settings")
  , requireNonEmptyDir envLibdir True (root </> "lib" </> "package.conf.d")
  , requireNonEmpty envBootJar (root </> "boot.jar")
  , requireDir envRtsClasses (root </> "rts-classes")
  , requireNonEmpty envRtsClasses
      (root </> "rts-classes" </> "ghcjvm" </> "rts" </> "JarMain.class")
  , requireNonEmpty envBcprovJar
      (root </> "deps" </> "bcprov-jdk18on-1.83.jar")
  , requireDir envNativeDir (root </> "nativedir")
  , requireNonEmpty envNativeDir (root </> "nativedir" </> "native.json")
  , requireNonEmptyDir envLicensesDir False (root </> "licenses")
  ]

-- | Defaults to install: every bound variable still unset or empty.
defaults :: FilePath -> IO [(String, String)]
defaults root = do
  pairs <- forM (installedEnv root) $ \(name, path) -> do
    current <- lookupEnv name
    pure (case current of
            Just value | not (null value) -> Nothing
            _ -> Just (name, path))
  pure [pair | Just pair <- pairs]

-- | A directory that is not itself a symbolic link.
requireDir :: String -> FilePath -> IO [String]
requireDir = requireDirKind False

-- | A directory reached through a symbolic link is accepted (the
-- pinned oracle @lib@, and the package database inside it).
requireDirLinked :: String -> FilePath -> IO [String]
requireDirLinked = requireDirKind True

requireDirKind :: Bool -> String -> FilePath -> IO [String]
requireDirKind allowLink label path = do
  followed <- probeStat path
  linked <- probeLink path
  pure (case (followed, linked) of
          (PFail msg, _) -> inspectFail label path msg
          (_, PFail msg) -> inspectFail label path msg
          (PStatus st, PStatus lst)
            | isDirectory st && (allowLink || not (isSymbolicLink lst)) -> []
          _ -> [label ++ ": missing, not a directory, or a symbolic link: "
                ++ path])

-- | A regular file that is not itself a symbolic link.
requireFile :: String -> FilePath -> IO [String]
requireFile label path = do
  followed <- probeStat path
  linked <- probeLink path
  pure (case (followed, linked) of
          (PFail msg, _) -> inspectFail label path msg
          (_, PFail msg) -> inspectFail label path msg
          (PStatus st, PStatus lst)
            | isRegularFile st && not (isSymbolicLink lst) -> []
          _ -> [label ++ ": missing, not a regular file, or a symbolic link: "
                ++ path])

-- | A non-empty regular file that is not itself a symbolic link.
-- Size comes from the same status that proved the kind.
requireNonEmpty :: String -> FilePath -> IO [String]
requireNonEmpty label path = do
  followed <- probeStat path
  linked <- probeLink path
  pure (case (followed, linked) of
          (PFail msg, _) -> inspectFail label path msg
          (_, PFail msg) -> inspectFail label path msg
          (PStatus st, PStatus lst)
            | isRegularFile st && not (isSymbolicLink lst)
              && fileSize st > 0 -> []
          _ -> [label ++ ": missing, not a regular file, empty, "
                ++ "or a symbolic link: " ++ path])

requireNonEmptyDir :: String -> Bool -> FilePath -> IO [String]
requireNonEmptyDir label allowLink path = do
  followed <- probeStat path
  linked <- probeLink path
  case (followed, linked) of
    (PFail msg, _) -> pure (inspectFail label path msg)
    (_, PFail msg) -> pure (inspectFail label path msg)
    (PStatus st, PStatus lst)
      | not (isDirectory st && (allowLink || not (isSymbolicLink lst))) ->
          pure [label ++ ": missing, not a directory, or a symbolic link: "
                ++ path]
      | otherwise -> do
          contents <- anyRegularFile path
          pure (case contents of
                  Left msg ->
                    [label ++ ": cannot inspect directory contents: "
                     ++ path ++ " (" ++ msg ++ ")"]
                  Right True -> []
                  Right False ->
                    [label ++ ": missing, not a directory, or empty: "
                     ++ path])
    _ -> pure [label ++ ": missing, not a directory, or a symbolic link: "
               ++ path]

-- | At least one regular file below the directory. Symbolic links to
-- files count; linked directories are not descended into, so cycles
-- through links cannot loop. An inspection failure other than a
-- provably absent entry is reported, never read as "empty".
anyRegularFile :: FilePath -> IO (Either String Bool)
anyRegularFile dir = do
  listed <- try (listDirectory dir) :: IO (Either IOException [String])
  case listed of
    Left err -> pure (Left (show err))
    Right names -> go names
  where
    go [] = pure (Right False)
    go (name : rest) = do
      hit <- visit (dir </> name)
      case hit of
        Left msg -> pure (Left msg)
        Right True -> pure (Right True)
        Right False -> go rest
    visit path = do
      linked <- probeLink path
      followed <- probeStat path
      case (linked, followed) of
        (PFail msg, _) -> pure (Left (path ++ ": " ++ msg))
        (_, PFail msg) -> pure (Left (path ++ ": " ++ msg))
        (PStatus lst, PStatus st)
          | isDirectory st && not (isSymbolicLink lst) ->
              anyRegularFile path
          | isRegularFile st -> pure (Right True)
          | otherwise -> pure (Right False)
        _ -> pure (Right False)
