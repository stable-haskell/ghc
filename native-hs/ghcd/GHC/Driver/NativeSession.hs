-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
{-# LANGUAGE PackageImports #-}

-- | In-process native compilation session over the pinned GHC 9.14
-- @GHC.Driver.@ API: the stage1-to-stage2 self-host door for native
-- object compilation, dependency generation and linking.
--
-- 'nativeSession' is deliberately a /library/ function, not a CLI: the
-- unified-binary router (outside this module) maps its argv onto it.
-- All flag semantics (@-c@, @--make@, @-dynamic-too@, @-hidir@,
-- @-odir@, @-o@, @-this-unit-id@, @-package-id@, @-i@, @-M@\/@-MF@,
-- @-package-db@, ...) are the pinned frontend's own, via
-- 'GHC.parseDynamicFlags'; this module adds no flag vocabulary of its
-- own and never spawns a compiler subprocess.  Native linking (when
-- the parsed flags request it) is the frontend's own Make link node,
-- which in turn drives the standard GHC-configured C compiler, as
-- upstream @ghc --make@ does.
--
-- See Note [NativeSession mode dispatch].
module GHC.Driver.NativeSession (nativeSession, noCodeSession, nativeBackpackTypecheck) where

import Control.Exception (IOException, SomeException, fromException, throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad (unless, when)
import System.Exit (ExitCode (..), exitFailure)
import Data.Char (isAlphaNum)
import Data.List (isPrefixOf, isSuffixOf)
import qualified GHC as G
-- The home GHC.Driver.Backend is the target registry. DynFlags
-- needs the Backend value from the linked compiler library.
import "ghc" GHC.Driver.Backend (noBackend)
import GHC.Driver.DynFlags (DynFlags (..), GhcLink (..), GhcMode (..))
import GHC.Driver.Env (hsc_logger)
import GHC.Driver.Make (LoadHowMuch (..), load)
import GHC.Driver.MakeFile (doMkDependHS)
import GHC.Driver.Monad (getSession)
import GHC.Driver.Phases (StopPhase (..))
import GHC.Driver.Session.Units (initMake)
import GHC.Driver.Backpack (doBackpack)
import GHC.Driver.Config.Parser (initParserOpts, supportedLanguagePragmas)
import GHC.Driver.Pipeline (oneShot)
import GHC.Parser.Header (getOptionsFromFile)
import GHC.Runtime.Loader (initializeSessionPlugins)
import GHC.Iface.Load (loadUserInterface)
import GHC.Iface.Recomp.Binary (fingerprintBinMem)
import GHC.Settings.Constants (hiVersion)
import GHC.Tc.Utils.Monad (initIfaceCheck)
import GHC.Types.PkgQual (PkgQual (NoPkgQual))
import GHC.Unit.Finder (FindResult (Found), findImportedModule)
import GHC.Unit.Module.ModIface (mi_mod_hash)
import GHC.Unit.Types (IsBootInterface (NotBoot))
import GHC.Utils.Binary (openBinMem, put_)
import GHC.Driver.Ppr (showPpr)
import GHC.Utils.Outputable (text)
import GHC.Types.SrcLoc (noLoc, unLoc)
import GHC.Types.Unique.Supply (initUniqSupply)

-- Note [NativeSession mode dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Separate GHC mode switches from ordinary dynamic flags. Parse
-- target files with the pinned driver to retain -x phase annotations
-- and linker inputs. Cabal compiles C during configuration and links
-- precompiled objects, neither of which are Haskell module names.
-- The Make path handles module graphs. OneShot handles -c, -E and
-- object-only linking without adding a dependency downsweep.
--
-- Failure is an 'IOError' (via 'userError'): a missing libdir,
-- an empty argv, a refused/unknown flag rejected by the frontend,
-- or a failed compile/link ('succeeded' = 'False') never returns
-- normally and never calls 'exitWith' -- the embedding CLI owns the
-- process exit code.  Diagnostics go to stderr through the session
-- logger, as in upstream @ghc@.

-- | Run one native GHC session in-process.
--
-- The first argument is the pinned frontend's libdir, passed
-- explicitly to 'G.runGhc' (never probed from the executable path,
-- so a stage1 binary can drive the pinned stage0 libdir and vice
-- versa).  The second is a raw GHC argv, e.g.
--
-- > nativeSession libdir ["--make", "-c", "Foo.hs", "-odir", "od", "-hidir", "od"]
-- > nativeSession libdir ["Main.o", "Lib.o", "-o", "prog", "-package-id", "base-..."]
-- > nativeSession libdir ["-M", "Foo.hs", "-MF", "Foo.d"]
--
-- Throws 'IOError' on any refusal or failed compilation/linking.
nativeSession :: FilePath -> [String] -> IO ()
nativeSession = nativeSessionCore "nativeSession" False

-- Note [NativeSession -fno-code lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @-fno-code@ is upstream GHC's typecheck-only lane: its
-- @parseDynamicFlags@ entry already sets @ghcLink = NoLink@ and
-- @backend = noBackend@ (Session.hs @fno-code@), so the Make load
-- and the one-shot pipeline write interfaces (when
-- @-fwrite-interface@ asks) and diagnostics but never object or
-- bytecode output. 'noCodeSession' is that lane as a dedicated
-- door, kept strict instead of quietly inheriting the generic
-- session: the raw argv must carry the exact @-fno-code@ token
-- plus a compile-only selector (@--make@ or @-c@), and must not
-- carry a link output (@-o@), a code-generating backend selector
-- (@-fobject-code@\/@-fbyte-code@), another mode (@-S@, @-E@,
-- @-M@, @--abi-hash@), or a unified production-door flag
-- (@--target@\/@--backend@\/@--boot-jar@\/@--rts-abi@\/@--entry@ --
-- the caller strips the production prefix before delegating).
-- Validation runs before any session starts, fail-closed. The
-- session then also forces @backend = noBackend@ and
-- @ghcLink = NoLink@ after flag parsing, so a later codegen
-- selector in the same argv can never re-enable emission even
-- if the raw scan and the frontend disagree. There is no
-- external-driver fallback: the pinned frontend library in
-- this process is the only compiler that runs.
-- See Note [NativeSession mode dispatch].

-- | Run one @-fno-code@ compile-only session in-process.
--
-- The argv is a raw GHC argv carrying @-fno-code@ and @--make@
-- or @-c@, e.g.
--
-- > noCodeSession libdir ["--make", "-fno-code", "-fwrite-interface", "Foo.hs"]
-- > noCodeSession libdir ["-c", "-fno-code", "Foo.hs", "-hidir", "od"]
--
-- Throws 'IOError' on any refusal or failed compilation.
noCodeSession :: FilePath -> [String] -> IO ()
noCodeSession libdir args = case validateNoCodeArgs args of
  Left err -> ioError (userError ("noCodeSession: " ++ err))
  Right () -> nativeSessionCore "noCodeSession" True libdir args

-- | Strict raw-argv gate for the @-fno-code@ lane (pure, total).
-- See Note [NativeSession -fno-code lane].
validateNoCodeArgs :: [String] -> Either String ()
validateNoCodeArgs args
  | null args = Left "empty argv (no targets)"
  | "-fno-code" `notElem` args = Left "missing -fno-code"
  | "--make" `notElem` args && "-c" `notElem` args =
      Left "-fno-code needs --make or -c (compile-only lane)"
  | (bad : _) <- filter isForbidden args =
      Left ("-fno-code lane refuses " ++ bad)
  | otherwise = Right ()
  where
    isForbidden t
      | t `elem` ["-o", "-S", "-E", "-M", "-MM", "--abi-hash"
                 , "-fobject-code", "-fbyte-code", "-fcode"] = True
      | any (`isPrefixOf` t) ["--target", "--backend", "--to-target"
                             , "--boot-jar", "--rts-abi", "--entry"] = True
      | "-o" `isPrefixOf` t && not ("-odir" `isPrefixOf` t)
          && not ("-outputdir" `isPrefixOf` t) = True
      | otherwise = False

-- Note [Backpack typecheck-only door]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One shape only (testlib @backpack_typecheck@; @bkpreex02@):
-- @--backpack <stem>.bkp -fno-code -fwrite-interface -outputdir
-- <stem>.out@ via pinned 'doBackpack' in-process, backend/link
-- forced off, no external fallback, 'nativeSessionCore' untouched.
-- Structure is gated here, and GhcdMain's @backpackDispatch@
-- admits only approved flag spellings before this session parses
-- argv; pinned 'G.parseDynamicFlags' / 'G.parseTargetFiles' then
-- validate them loudly (@.bkp@ classifies as a source there).
-- Recipe pragmas refuse via the pinned header reader
-- 'getOptionsFromFile' (the same call 'doBackpack' makes before
-- reapplying them), checked BEFORE 'initializeSessionPlugins' so
-- untrusted pragmas never reach host plugins: 'doBackpack' would
-- otherwise let a recipe @OPTIONS_GHC@ re-enable a backend.
-- Source errors: 'G.printException' in 'Ghc', exit 1.
-- See Note [NativeSession mode dispatch].
nativeBackpackTypecheck :: FilePath -> [String] -> IO ()
nativeBackpackTypecheck libdir args
  | null libdir = failWith "empty libdir"
  | otherwise = case shapeBackpackArgs args of
      Left why -> failWith why
      Right (recipe, rest) -> do
        r <- try (G.runGhc (Just libdir) (backpackSession recipe rest))
          :: IO (Either SomeException ())
        case r of
          Left e -> case fromException e :: Maybe ExitCode of
            Just code -> throwIO code
            Nothing -> case fromException e :: Maybe IOException of
              Just ioe -> throwIO ioe
              Nothing -> failWith (show e)
          Right () -> pure ()
  where
    failWith msg = ioError (userError ("nativeBackpackTypecheck: " ++ msg))

-- | Structural gate only: head token, one bare recipe, exactly
-- one @-fno-code@, exactly one @-outputdir <stem>.out@ pair.
shapeBackpackArgs :: [String] -> Either String (FilePath, [String])
shapeBackpackArgs ("--backpack" : recipe : rest)
  | not (validBkpRecipe recipe) =
      Left ("--backpack needs one bare <stem>.bkp recipe: " ++ recipe)
  | count "-fno-code" rest /= 1 =
      Left "want exactly one -fno-code (typecheck-only Backpack lane)"
  | otherwise = case pairs rest of
      [[v]] | v == stem ++ ".out" -> Right (recipe, rest)
      _ -> Left "-outputdir needs exactly one <stem>.out value"
  where
    stem = take (length recipe - 4) recipe
    count t = length . filter (== t)
    pairs (t : v : ts) | t == "-outputdir" = [v] : pairs ts
    pairs (_ : ts) = pairs ts
    pairs _ = []
shapeBackpackArgs _ =
  Left "want: --backpack <stem>.bkp -fno-code -outputdir <stem>.out ..."

validBkpRecipe :: String -> Bool
validBkpRecipe recipe
  | ".bkp" `isSuffixOf` recipe = case take (length recipe - 4) recipe of
      (c : cs) -> (isAlphaNum c || c == '_')
                  && all (\x -> isAlphaNum x || x `elem` "_-.") cs
      [] -> False
  | otherwise = False

backpackSession :: FilePath -> [String] -> G.Ghc ()
backpackSession recipe rest = do
  env0 <- getSession
  df0 <- G.getSessionDynFlags
  -- Match ghc/Main.hs for non-interactive compilation. Set the default
  -- before parsing the command line so an explicit -v0 remains quiet.
  (df1, files, _warns) <- G.parseDynamicFlags (hsc_logger env0)
                           (df0 { verbosity = 1 }) (map noLoc (recipe : rest))
  let (df3, sources, objects) = G.parseTargetFiles df1 (map unLoc files)
  when (map fst sources /= [recipe] || not (null objects)
        || outputFile_ df3 /= Nothing || dynOutputFile_ df3 /= Nothing) $
    liftIO (failBkp "want exactly the one .bkp recipe and no -o output")
  _ <- G.setSessionDynFlags df3 { ghcMode = CompManager
                                , backend = noBackend
                                , ghcLink = NoLink }
  liftIO $ initUniqSupply (initialUnique df3) (uniqueIncrement df3)
  G.handleSourceError
    (\e -> G.printException e >> liftIO (throwIO (ExitFailure 1)))
    (do
      (_pw, srcOpts) <- liftIO $ getOptionsFromFile (initParserOpts df3)
                          (supportedLanguagePragmas df3) recipe
      when (not (null srcOpts)) $
        liftIO (failBkp "refuses flag-bearing pragmas in the .bkp recipe")
      initializeSessionPlugins
      doBackpack [recipe])
  where
    failBkp msg = ioError (userError ("nativeBackpackTypecheck: " ++ msg))

nativeSessionCore :: String -> Bool -> FilePath -> [String] -> IO ()
nativeSessionCore label forceNoCode libdir args
  | null libdir = failWith "empty libdir"
  | null args = failWith "empty argv (no targets)"
  | otherwise = do
      let checked = if forceNoCode
                      then G.handleSourceError (\e -> G.printException e >> liftIO exitFailure) session
                      else session
      r <- try (G.runGhc (Just libdir) checked) :: IO (Either SomeException ())
      case r of
        Left e | forceNoCode, Just code <- (fromException e :: Maybe ExitCode) -> throwIO code
        Left e -> case fromException e :: Maybe IOException of
          Just ioe -> throwIO ioe
          Nothing -> failWith (show e)
        Right () -> pure ()
  where
    failWith msg = ioError (userError (label ++ ": " ++ msg))

    session = do
      env0 <- getSession
      df0 <- G.getSessionDynFlags
      (df1, files, _warns) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc args)
      ex <- either (liftIO . failWith) pure (extractModeTokens (map unLoc files))
      when (null (exTargets ex)) $ liftIO (failWith "no target files")
      let mode | exDepend ex = MkDepend
               | exMake ex = CompManager
               | otherwise = OneShot
          df2 = df1 { ghcMode = mode
                    , backend = if forceNoCode then noBackend else backend df1
                    , ghcLink = if exCompileOnly ex || forceNoCode then NoLink else ghcLink df1
                    , depMakefile = maybe (depMakefile df1) id (exDepMakefile ex)
                    , depIncludePkgDeps = not (exMm ex) && depIncludePkgDeps df1
                    }
          (df3, sources, objects) = G.parseTargetFiles df2 (exTargets ex)
      when (null sources && null objects) $ liftIO (failWith "no input files")
      _ <- G.setSessionDynFlags df3
      liftIO $ initUniqSupply (initialUnique df3) (uniqueIncrement df3)
      when (exAbiHash ex && (mode /= OneShot || exCompileOnly ex || not (null objects))) $
        liftIO (failWith "--abi-hash requires module names only")
      case mode of
        MkDepend -> doMkDependHS (map fst sources)
        CompManager -> do
          targets <- initMake sources
          unless (null targets) $ do
            mapM (\(file, phase) -> G.guessTarget file Nothing phase) targets >>= G.setTargets
            res <- load LoadAllTargets
            unless (G.succeeded res) $
              liftIO (if forceNoCode then exitFailure else failWith "compilation or linking failed")
        OneShot | exAbiHash ex -> nativeAbiHash (map fst sources)
        OneShot -> do
          env <- getSession
          liftIO (oneShot env (exStop ex) sources)

-- See Note [NativeSession mode dispatch].
data Extracted = Extracted
  { exTargets :: [String]
  , exDepend :: Bool
  , exCompileOnly :: Bool
  , exDepMakefile :: Maybe FilePath
  , exMm :: Bool
  , exMake :: Bool
  , exAbiHash :: Bool
  , exStop :: StopPhase
  }

extractModeTokens :: [String] -> Either String Extracted
extractModeTokens = go (Extracted [] False False Nothing False False False NoStop)
  where
    go acc [] = Right acc {exTargets = reverse (exTargets acc)}
    go acc (t : rest)
      | t == "--abi-hash" = go acc {exAbiHash = True} rest
      | t == "-M" = go acc {exDepend = True} rest
      | t == "-MM" = go acc {exDepend = True, exMm = True} rest
      | t == "-c" = go acc {exCompileOnly = True} rest
      | t == "--make" = go acc {exMake = True} rest
      | t == "-E" = go acc {exCompileOnly = True, exStop = StopPreprocess} rest
      | t == "-S" = go acc {exCompileOnly = True, exStop = StopAs} rest
      | t == "-MF" = case rest of
          (f : rest') -> go acc {exDepMakefile = Just f} rest'
          [] -> Left "dangling -MF (missing dependency file operand)"
      | "-MF" `isPrefixOf` t && length t > 3 =
          go acc {exDepMakefile = Just (drop 3 t)} rest
      | t == "-x" = case rest of
          (lang : more) -> go acc {exTargets = lang : t : exTargets acc} more
          [] -> Left "missing -x language"
      | "-" `isPrefixOf` t && t /= "-" = Left ("unsupported native flag: " ++ t)
      | otherwise = go acc {exTargets = t : exTargets acc} rest

-- Note [Native package ABI fingerprints]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Cabal registers a library by asking the native driver for its ABI.
-- GHC 9.14 ghc/Main.hs:abiHash serializes hiVersion, followed by each
-- module ABI fingerprint in argument order. Use the session finder and
-- interface loader, including the home unit and configured interface
-- suffix. The separate unified --abi-hash FILE query hashes file bytes.
-- See Note [Native package ABI fingerprints].
nativeAbiHash :: [String] -> G.Ghc ()
nativeAbiHash names = do
  env <- getSession
  flags <- G.getSessionDynFlags
  let findModule name = do
        result <- findImportedModule env (G.mkModuleName name) NoPkgQual
        case result of
          Found _ m -> pure m
          _ -> ioError (userError ("--abi-hash: cannot find module " ++ name))
      context = text "abiHash"
  liftIO $ do
    modules <- mapM findModule names
    interfaces <- initIfaceCheck context env $
      mapM (loadUserInterface NotBoot context) modules
    buffer <- openBinMem 3072
    put_ buffer hiVersion
    mapM_ (put_ buffer . mi_mod_hash) interfaces
    fingerprintBinMem buffer >>= putStrLn . showPpr flags
