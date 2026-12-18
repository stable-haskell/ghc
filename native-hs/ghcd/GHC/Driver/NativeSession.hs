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
module GHC.Driver.NativeSession (nativeSession, noCodeSession, nativeBackpackTypecheck, nativeBackpackCompile, backpackCliExtensionFlag) where

import Control.Exception (IOException, SomeException, fromException, throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad (unless, when)
import System.Exit (ExitCode (..), exitFailure)
import Data.Char (isAlphaNum, toLower)
import Data.List (isPrefixOf, isSuffixOf, stripPrefix)
import Data.Maybe (isJust)
import qualified GHC.Data.EnumSet as EnumSet
import qualified GHC.LanguageExtensions as LangExt
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Config.Logger (initLogFlags)
import GHC.Driver.Errors (printOrThrowDiagnostics)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Driver.Flags (GeneralFlag (..))
import GHC.Utils.Logger (setLogFlags)
import GHC.Settings (ToolSettings (..))
import qualified GHC as G
-- The home GHC.Driver.Backend is the target registry. DynFlags
-- needs the Backend value from the linked compiler library.
import "ghc" GHC.Driver.Backend (noBackend, backendSupportsInterfaceWriting)
import GHC.Driver.DynFlags (DynFlags (..), GhcLink (..), GhcMode (..), Language (..), gopt, languageExtensions)
import GHC.Driver.Env (hsc_logger, hsc_units)
import GHC.Driver.Make (LoadHowMuch (..), load)
import GHC.Driver.MakeFile (doMkDependHS)
import GHC.Driver.Monad (getSession)
import GHC.Driver.Phases (StopPhase (..))
import GHC.Driver.Session (parseDynamicFilePragma)
import GHC.Driver.Session.Units (initMake)
import GHC.Driver.Backpack (doBackpack)
import GHC.Driver.BackpackCapture (BackpackCapture, newBackpackCapture, installBackpackCapture, finishBackpackCapture, recordBackpackUnitKinds)
import GHC.Unit.Info (unitExposedModules)
import GHC.Unit.State (listUnitInfo, unitId, unitIsIndefinite)
import MstgAst (MstgModule)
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
import GHC.Types.SrcLoc (mkGeneralLocated, noLoc, unLoc)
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
-- Failure mirrors upstream @ghc\/Main.hs@: the whole business is
-- wrapped in 'G.handleSourceError', so a source error (type, role
-- or @.hs-boot@ interface conflict, missing module, SafeHaskell
-- trust) is pretty-printed by 'G.printException' -- caret snippet
-- and illustrator quotes intact -- and rethrown as
-- @ExitFailure 1@, never flattened through 'show' into a
-- @userError@ wrapper.  A failed @--make@ 'load' likewise exits 1
-- with no added message: its diagnostics already went to stderr
-- through the session logger.  Only pre-business refusals (missing
-- libdir, empty argv, unsupported mode token, no targets) and
-- non-source exceptions remain 'IOError's for the embedding CLI.
-- See Note [NativeSession upstream exit semantics].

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
-- Throws 'IOError' on a pre-business refusal and @ExitFailure 1@
-- (after the pretty diagnostic) on any failed compilation/linking.
-- See Note [NativeSession upstream exit semantics].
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
-- Throws 'IOError' on a pre-business refusal and @ExitFailure 1@
-- (after the pretty diagnostic) on any failed compilation.
-- See Note [NativeSession upstream exit semantics].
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
-- Recipe pragmas are gated via the pinned header reader
-- 'getOptionsFromFile' (the same call 'doBackpack' makes before
-- reapplying them), checked BEFORE 'initializeSessionPlugins' so
-- untrusted pragmas never reach host plugins: 'doBackpack' would
-- otherwise let a recipe @OPTIONS_GHC@ re-enable a backend.
-- Only 'backpackAllowedPragmaOptions' survive that gate.
-- Command-line flags are gated the same way: GhcdMain admits
-- @-X@ tokens only via 'backpackCliExtensionFlag', and
-- 'backpackSession' validates the effective parsed 'DynFlags'
-- (extensions, plugins, preprocessor/tool settings) before
-- 'initializeSessionPlugins' and 'doBackpack'.
-- See Note [Backpack effective session gate].
-- See Note [Backpack recipe pragma allowlist].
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


-- Note [Backpack concrete compile door]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The typecheck-only door above forces @noBackend@, so pinned
-- 'doBackpack' elaborates concrete units through its @CompSession@
-- and @ExeSession@ paths with code generation disabled: no STG is
-- ever produced and no object exists. This door is the concrete
-- counterpart: the same structural and effective-session gates,
-- but @-fno-code@ is refused, the parsed (real) backend stands,
-- @Opt_ForceRecomp@ defeats upsweep skipping of stale outputs,
-- link stays @NoLink@ (no native link is ever attempted), and
-- 'GHC.Driver.BackpackCapture.installBackpackCapture' records the
-- post-unarisation STG of every concrete/elaborated unit the
-- pinned graph compiles. Indefinite TcSession units still write
-- only interfaces, exactly as upstream. The result is the captured
-- @[(unit, module)]@ MSTG, sorted, fail-closed on hook failure,
-- duplicate capture or an empty capture -- except a genuinely
-- indefinite-only or definite signature-only run, whose empty
-- capture is accepted only on pinned @addUnit@ registration
-- evidence (indefiniteness or empty checked exposed modules;
-- Note [Backpack indefinite-only capture] in
-- GHC.Driver.BackpackCapture) and publishes nothing. Success
-- therefore means real compilation (or genuine indefinite-only
-- or signature-only typechecking) happened, never a
-- guessed progress line.
--
-- The shaped @-o@ is compared against 'outputFile_' -- the field
-- pinned @parseDynamicFlags@ sets for @-o@
-- (@sepArg (setOutputFile . Just)@) -- never 'dynOutputFile_',
-- which is @-dyno@'s field and must stay 'Nothing'. Both output
-- fields are cleared in the forced session before nested
-- elaboration: pinned @withBkpSession@ inherits 'outputFile_' /
-- 'dynOutputFile_' into its @ExeSession@, and this lane must
-- never let the pinned graph link or write to the user's @-o@
-- name (GhcdMain publishes the packaged jar there itself).
-- See Note [Backpack concrete STG capture]
-- (GHC.Driver.BackpackCapture).
-- See Note [Backpack concrete MagicHash and UnboxedTuples] for
-- this door's additional recipe-syntax extensions and the
-- deferred bkp46 / T20396 assessments.
nativeBackpackCompile :: FilePath -> [String] -> IO (Either String [((String, String), MstgModule)])
nativeBackpackCompile libdir args
  | null libdir = failWith "empty libdir"
  | otherwise = case shapeBackpackCompileArgs args of
      Left why -> failWith why
      Right (recipe, rest, _mOut) -> do
        store <- newBackpackCapture
        r <- try (G.runGhc (Just libdir) (backpackCompileSession store recipe rest))
          :: IO (Either SomeException ())
        case r of
          Left e -> case fromException e :: Maybe ExitCode of
            Just code -> throwIO code
            Nothing -> case fromException e :: Maybe IOException of
              Just ioe -> throwIO ioe
              Nothing -> failWith (show e)
          Right () -> finishBackpackCapture store
  where
    failWith msg = ioError (userError ("nativeBackpackCompile: " ++ msg))

-- | Structural gate for the concrete door: head token, one bare
-- recipe, no @-fno-code@, no backend/mode selector, exactly one
-- @-outputdir <stem>.out@ pair, at most one bare @-o <out>@ pair.
shapeBackpackCompileArgs :: [String] -> Either String (FilePath, [String], Maybe FilePath)
shapeBackpackCompileArgs ("--backpack" : recipe : rest)
  | not (validBkpRecipe recipe) =
      Left ("--backpack needs one bare <stem>.bkp recipe: " ++ recipe)
  | "-fno-code" `elem` rest =
      Left "compile lane refuses -fno-code (concrete units compile for real; use the typecheck door for -fno-code)"
  | (bad : _) <- filter (`elem` forbidden) rest =
      Left ("compile lane refuses " ++ bad)
  | otherwise = case (pairs "-outputdir" rest, pairs "-o" rest) of
      ([[v]], []) | v == stem ++ ".out" -> Right (recipe, rest, Nothing)
      ([[v]], [[o]]) | v == stem ++ ".out", validBareOut o -> Right (recipe, rest, Just o)
      _ -> Left "want exactly one -outputdir <stem>.out and at most one -o <bare-out>"
  where
    stem = take (length recipe - 4) recipe
    forbidden = ["-fobject-code", "-fbyte-code", "-fasm", "-fllvm"
                , "-fcmm-code", "-fcode", "-S", "-E"]
    validBareOut o = not (null o) && '/' `notElem` o && '\\' `notElem` o
                     && not ("-" `isPrefixOf` o) && o /= "." && o /= ".."
                     && o /= recipe && o /= stem ++ ".out"
                     && not (".bkp" `isSuffixOf` o)
    pairs flag (t : v : ts) | t == flag = [v] : pairs flag ts
    pairs flag (_ : ts) = pairs flag ts
    pairs _ _ = []
shapeBackpackCompileArgs _ =
  Left "want: --backpack <stem>.bkp [-o <out>] -outputdir <stem>.out ..."

backpackCompileSession :: BackpackCapture -> FilePath -> [String] -> G.Ghc ()
backpackCompileSession store recipe rest = do
  env0 <- getSession
  df0 <- G.getSessionDynFlags
  (df1, files, _warns) <- G.parseDynamicFlags (hsc_logger env0)
                           (df0 { verbosity = 1
                                , generalFlags =
                                    EnumSet.insert Opt_WriteInterface (generalFlags df0) })
                           (map noLoc (recipe : rest))
  let (df3, sources, objects) = G.parseTargetFiles df1 (map unLoc files)
      shapedOut = case outValues rest of
                    [v] -> Just v
                    [] -> Nothing
                    _ -> Just ""
  when (map fst sources /= [recipe] || not (null objects)
        || outputFile_ df3 /= shapedOut
        || dynOutputFile_ df3 /= Nothing) $
    liftIO (failBkp "want exactly the one .bkp recipe and the shaped -o output (no -dyno)")
  unless (backendSupportsInterfaceWriting (backend df3)) $
    liftIO (failBkp "compile lane needs a real backend (refuses -fno-code/noBackend session)")
  case backpackConcreteEffectiveDefects df0 df3 of
    (d : _) -> liftIO (failBkp ("refuses execution-capable effective "
                                ++ "Backpack session: " ++ d))
    [] -> pure ()
  let dfForced = df3 { ghcMode = CompManager
                     , backend = backend df3
                     , ghcLink = NoLink
                     , outputFile_ = Nothing
                     , dynOutputFile_ = Nothing
                     , generalFlags = EnumSet.insert Opt_ForceRecomp (generalFlags df3) }
  _ <- G.setSessionDynFlags dfForced
  liftIO $ initUniqSupply (initialUnique df3) (uniqueIncrement df3)
  G.handleSourceError
    (\e -> G.printException e >> liftIO (throwIO (ExitFailure 1)))
    (do
      (_pw, srcOpts) <- liftIO $ getOptionsFromFile (initParserOpts df3)
                          (supportedLanguagePragmas df3) recipe
      unless (backpackConcretePragmaOptionsAllowed (map unLoc srcOpts)) $
        liftIO (failBkp "refuses flag-bearing pragmas in the .bkp recipe")
      (dfEff, unhandled, _hw) <-
        parseDynamicFilePragma (hsc_logger env0) dfForced srcOpts
      unless (null unhandled) $
        liftIO (failBkp "refuses flag-bearing pragmas in the .bkp recipe")
      case backpackConcreteEffectiveDefects df0 dfEff of
        (d : _) -> liftIO (failBkp ("refuses execution-capable effective "
                                    ++ "Backpack session: " ++ d))
        [] -> pure ()
      unless (gopt Opt_WriteInterface dfEff) $
        liftIO (failBkp "compile lane refuses -fno-write-interface (indefinite units must write interfaces for instantiation)")
      installBackpackCapture (backpackOptArg rest) store
      initializeSessionPlugins
      -- Snapshot registered unit ids before elaboration; pinned
      -- doBackpack registers each built unit via addUnit after its
      -- session completes, so the post-run diff is exactly this
      -- run's units with their unitIsIndefinite flags and checked
      -- unitExposedModules emptiness (pinned buildUnit registers
      -- only HsSrcFile modules exposed, so a definite
      -- signature-only unit exposes []). See Note
      -- [Backpack indefinite-only capture].
      envBefore <- getSession
      let beforeIds = map unitId (listUnitInfo (hsc_units envBefore))
      doBackpack [recipe]
      envAfter <- getSession
      liftIO $ recordBackpackUnitKinds store
        [ (unitIsIndefinite info, null (unitExposedModules info))
        | info <- listUnitInfo (hsc_units envAfter)
        , unitId info `notElem` beforeIds ])
  where
    failBkp msg = ioError (userError ("nativeBackpackCompile: " ++ msg))
    outValues (a : b : ts) | a == "-o" = b : outValues ts
    outValues (_ : ts) = outValues ts
    outValues [] = []
    backpackOptArg rs = case reverse [a | a <- rs, a `elem` ["-O", "-O0", "-O1", "-O2"]] of
                          ("-O" : _) -> "-O1"
                          (a : _) -> a
                          [] -> "-O0"

validBkpRecipe :: String -> Bool
validBkpRecipe recipe
  | ".bkp" `isSuffixOf` recipe = case take (length recipe - 4) recipe of
      (c : cs) -> (isAlphaNum c || c == '_')
                  && all (\x -> isAlphaNum x || x `elem` "_-.") cs
      [] -> False
  | otherwise = False

-- Note [Backpack recipe pragma allowlist]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'getOptionsFromFile' (pinned @GHC.Parser.Header@) is the only
-- header parser consulted here; no recipe text is scanned.
-- 'checkExtension' turns each @LANGUAGE@ name into the exact token
-- @-X\<name>@ after checking it against 'supportedLanguagePragmas',
-- but the returned list flattens @LANGUAGE@, @OPTIONS_GHC@,
-- @INCLUDE@ and doc-options into indistinguishable located strings,
-- so a token's origin cannot be recovered from the list alone. The
-- gate therefore validates that flattened list by exact token
-- equality: every token must be one of
-- 'backpackAllowedPragmaOptions', otherwise the whole list refuses
-- with the pre-existing flag-bearing-pragma failure, before
-- 'initializeSessionPlugins'. Exact equality fails closed on any
-- @OPTIONS_GHC@ quoting or @=@ trickery that does not reproduce an
-- admitted token byte-for-byte, and one disallowed token denies
-- the entire mixed list.
--
-- Each admitted extension was reviewed against the pinned frontend
-- source: it toggles parser, renamer or typechecker behaviour only
-- (language editions; kind, type-class and type-family machinery;
-- record and pattern grammar) and cannot load a plugin, run a
-- Template Haskell or quasi-quote splice, invoke a preprocessor or
-- other external program, or select a backend -- and
-- 'backpackSession' has already forced @noBackend@\/@NoLink@
-- regardless. Execution-adjacent extensions (@TemplateHaskell@,
-- @QuasiQuotes@, @CApiFFI@, @MagicHash@, @CPP@) and every
-- non-@-X@ token (@-f*@, @-F@, @-pgm*@, @-#include@,
-- @-haddock-opts@) are absent from the list and refuse on this
-- (typecheck-only) door. The concrete door admits four of
-- them as recipe syntax; see Note [Backpack concrete MagicHash
-- and UnboxedTuples].
-- 'doBackpack' re-parses the same file with the same pinned parser
-- and reapplies only tokens that passed here.
-- See Note [Backpack typecheck-only door].

-- | Exact header-option tokens a @.bkp@ recipe may carry into
-- 'doBackpack': reviewed parser\/typechecker-only @-X@ extensions.
-- See Note [Backpack recipe pragma allowlist].
backpackAllowedPragmaOptions :: [String]
backpackAllowedPragmaOptions =
  [ "-XAllowAmbiguousTypes"
  , "-XConstraintKinds"
  , "-XDataKinds"
  , "-XDatatypeContexts"
  , "-XDefaultSignatures"
  , "-XDuplicateRecordFields"
  , "-XFlexibleContexts"
  , "-XFlexibleInstances"
  , "-XFunctionalDependencies"
  , "-XGADTs"
  , "-XHaskell2010"
  , "-XImpredicativeTypes"
  , "-XIncoherentInstances"
  , "-XKindSignatures"
  , "-XMultiParamTypeClasses"
  , "-XNoImplicitPrelude"
  , "-XPatternSynonyms"
  , "-XPolyKinds"
  , "-XRank2Types"
  , "-XRankNTypes"
  , "-XRoleAnnotations"
  , "-XScopedTypeVariables"
  , "-XStandaloneKindSignatures"
  , "-XTypeApplications"
  , "-XTypeFamilies"
  , "-XTypeOperators"
  , "-XTypeSynonymInstances"
  ]

-- Note [Backpack concrete MagicHash and UnboxedTuples]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The concrete door ('backpackCompileSession') admits exactly
-- @-XMagicHash@ and @-XUnboxedTuples@ on top of
-- 'backpackAllowedPragmaOptions', as recipe-header syntax only:
-- they toggle parser/renamer/typechecker handling of @#@ literals,
-- unboxed types and unboxed tuple/sum patterns (upstream
-- @rep-poly/RepPolyBackpack2@) and cannot load a plugin, run a
-- splice, invoke a preprocessor, or select a backend. Every other
-- gate is unchanged: the typecheck-only door keeps
-- 'backpackAllowedPragmaOptions' / 'backpackAllowedExtensions',
-- the command-line selection ('backpackCliExtensionFlag') still
-- refuses both tokens on either door (they remain negation-only
-- names in 'backpackDeniedExtensionNames'), and the effective
-- session still refuses plugins, splices, CPP and tool settings.
-- Pinned @GHC.Driver.Flags.impliedXFlags@ turns
-- @UnboxedTuples@ on with @UnboxedSums@, so the concrete
-- effective list carries @UnboxedSums@ as an implied-only entry,
-- exactly like the implied entries in
-- 'backpackAllowedExtensions'; @-XUnboxedSums@ itself is never a
-- user token on either door.
--
-- @UnliftedDatatypes@ joins them on the concrete door only
-- (upstream @rep-poly/RepPolyBackpack5@): it toggles
-- representation checking of unlifted datatypes
-- (@data Number l :: TYPE (Rep l)@) and cannot load a plugin,
-- run a splice, invoke a preprocessor, or select a backend.
-- Pinned @impliedXFlags@ turns on exactly @DataKinds@ and
-- @StandaloneKindSignatures@ with it, both already in
-- 'backpackAllowedExtensions', so the concrete effective list
-- adds only @LangExt.UnliftedDatatypes@ itself. It remains a
-- negation-only name for the CLI selection, like the other two.
--
-- @CApiFFI@ joins them on the concrete door only (upstream
-- @bkp09@\/@bkp15@), admitted as syntax only under the concrete
-- door's refusing foreign hooks (Note [Backpack concrete
-- no-foreign hooks] in GHC.Driver.BackpackCapture): the header
-- gate sees only the flattened option list (see Note [Backpack
-- recipe pragma allowlist]) and bodies are elaborated later by
-- 'doBackpack', so admission alone would lex @foreign ... capi@
-- in bodies and reach pinned C-stub generation for exports (which
-- produce no STG foreign op an MSTG scan could catch). The
-- installed 'GHC.Driver.Hooks.tcForeignImportsHook' /
-- 'tcForeignExportsHook' therefore abort typechecking of any
-- actual foreign declaration in a @CApiFFI@-enabled unit (gated
-- on the module's actual flags, so non-@CApiFFI@ @ccall@ under
-- the default\/@Haskell2010@ closure delegates exactly as
-- before), before desugaring,
-- STG capture and stub generation: no executable native call and
-- no C header (the only consumer of a @CTYPE@ annotation, via a
-- foreign declaration over that type) is reachable, while
-- @bkp09@ (no @foreign@) and @bkp15@ (CTYPE on an ordinary
-- datatype used only as a Haskell constructor) elaborate as
-- ordinary Haskell. Pinned @impliedXFlags@ has no @CApiFFI@
-- entry, so the concrete effective list adds only
-- @LangExt.CApiFFI@ itself; it remains a negation-only name for
-- the CLI selection and remains absent from the typecheck door.
--
-- @bkp46@'s @OPTIONS_GHC -O@ and @T20396@'s dump header
-- (@-ddump-simpl -dsuppress-all -dsuppress-uniques@) join the
-- concrete door only, as exactly those four tokens (no broad
-- pragma gate): bare @-O@ is pinned optimisation level 1
-- (@-O0@\/@-O1@\/@-O2@ pragma spellings are not admitted; they
-- remain CLI-shaped only), and the three @-d*@ tokens set pinned
-- dump\/suppress flags. All four are pinned dynamic flags
-- (@GHC.Driver.Session.flagsDynamic@, via
-- 'parseDynamicFilePragma'), so @doBackpack@ reapplies them
-- itself and the concrete session's @unhandled@ check still
-- refuses anything the pinned parser does not handle; the
-- @T20396@ simpl dump is the pinned tidier's own logger output
-- on this code-generating door, never synthesized text. None of
-- the four enables an extension, plugin, splice, preprocessor
-- or tool setting, so 'backpackConcreteAllowedExtensions' and
-- 'backpackConcreteEffectiveDefects' are unchanged and the
-- effective-session gate above still runs on the
-- header-applied flags. The typecheck-only door admits none of
-- them, and the CLI vocabulary ('backpackCliExtensionFlag',
-- GhcdMain's flag shapes) is unchanged.
-- See Note [Backpack recipe pragma allowlist].
-- See Note [Backpack effective session gate].

-- | Concrete-door header tokens: the shared allowlist plus exactly
-- the approved syntax extensions and the four approved pinned
-- flag tokens.
-- See Note [Backpack concrete MagicHash and UnboxedTuples].
backpackConcreteAllowedPragmaOptions :: [String]
backpackConcreteAllowedPragmaOptions =
  backpackAllowedPragmaOptions
  ++ ["-XMagicHash", "-XUnboxedTuples", "-XUnliftedDatatypes", "-XCApiFFI",
      "-O", "-ddump-simpl", "-dsuppress-all", "-dsuppress-uniques"]

-- Note [Backpack standard recipe pragmas]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Standard upstream @.bkp@ recipes carry ordinary module pragmas
-- beyond the small reviewed list above: @LANGUAGE@ names such as
-- @RecordWildCards@, @NamedFieldPuns@ or @GeneralizedNewtypeDeriving@
-- and @OPTIONS_GHC@ warning flags such as @-Wall@ or @-Werror@ (the
-- @T20396@\/@bkp09@\/@bkp15@\/@bkp16@\/@bkp46@ cluster and friends).
-- Refusing every such recipe wholesale mismatches pinned stock GHC,
-- which applies those pragmas through its own header parser. The
-- header gate therefore admits, per token of the flattened pinned
-- 'getOptionsFromFile' list: (a) an exact reviewed token from
-- 'backpackAllowedPragmaOptions' \/ 'backpackConcreteAllowedPragmaOptions';
-- (b) @-X\<Name>@ for any extension name outside the door's
-- execution-adjacent denied set, and any @-XNo\<Name>@ negation
-- (a negation only ever disables); (c) a warning token @-W...@
-- (warning selection only, no tool, path or backend effect -- the
-- pinned parser still rejects unknown spellings). Every other token
-- refuses the whole list with the flag-bearing-pragma failure, in
-- particular tool-override and path-escape flags (@-pgm*@, @-F@,
-- @-optP@\/@-optF@ families, @-package-db@, @-package-env@,
-- @-working-dir@, @-i@ include paths), backend\/mode selectors
-- (@-fobject-code@, @-fplugin@, @-fno-code@, @-O<n>@ pragma spellings
-- on either door) and execution-adjacent extensions
-- (@TemplateHaskell@, @QuasiQuotes@, @CPP@ and kin; on the
-- typecheck-only door also @CApiFFI@, @MagicHash@, @UnboxedTuples@,
-- @UnboxedSums@ and @UnliftedDatatypes@, whose concrete-door
-- admission is unchanged). Admission here is syntax only: the
-- effective-session gate below re-validates the flags resulting
-- from 'parseDynamicFilePragma' against the matching denied
-- extension set (plus plugin\/preprocessor\/tool checks) before
-- 'initializeSessionPlugins' and 'doBackpack', exactly as before.
-- See Note [Backpack recipe pragma allowlist].
-- See Note [Backpack concrete MagicHash and UnboxedTuples].

-- | Extension names never admitted positively by a @.bkp@ recipe
-- header token on either Backpack door: execution-adjacent
-- extensions (splices, quoting, preprocessing, foreign primaries
-- and parallel arrays). @-XNo\<name>@ negations of these names stay
-- admitted (inert). See Note [Backpack standard recipe pragmas].
backpackCommonDeniedPragmaNames :: [String]
backpackCommonDeniedPragmaNames =
  [ "TemplateHaskell", "TemplateHaskellQuotes", "QuasiQuotes", "Cpp"
  , "GHCForeignImportPrim", "InterruptibleFFI", "JavaScriptFFI"
  , "ParallelArrays", "UnliftedFFITypes" ]

-- | Typecheck-door denied header names: the common set plus the
-- concrete-only syntax extensions (see Note [Backpack concrete
-- MagicHash and UnboxedTuples]).
backpackTypecheckDeniedPragmaNames :: [String]
backpackTypecheckDeniedPragmaNames =
  backpackCommonDeniedPragmaNames
  ++ ["CApiFFI", "MagicHash", "UnboxedTuples", "UnboxedSums"
     , "UnliftedDatatypes"]

-- | Concrete-door denied header names: the common set plus
-- @UnboxedSums@, which is never a user token (it is effective-only,
-- implied by @UnboxedTuples@). See Note [Backpack concrete
-- MagicHash and UnboxedTuples].
backpackConcreteDeniedPragmaNames :: [String]
backpackConcreteDeniedPragmaNames =
  backpackCommonDeniedPragmaNames ++ ["UnboxedSums"]

-- | One header token admitted under the given denied-name set and
-- exact-token list. See Note [Backpack standard recipe pragmas].
backpackPragmaTokenAllowed :: [String] -> [String] -> String -> Bool
backpackPragmaTokenAllowed denied exact tok
  | tok `elem` exact = True
  | Just n <- stripPrefix "-XNo" tok = validPragmaName n
  | Just n <- stripPrefix "-X" tok =
      validPragmaName n
      && (map toLower n) `notElem` map (map toLower) denied
  | Just rest <- stripPrefix "-W" tok = validWarningToken rest
  | otherwise = False
  where
    validPragmaName [] = False
    validPragmaName (c : cs) = isAlphaNum c && all isAlphaNum cs
    validWarningToken [] = False
    validWarningToken cs =
      all (\c -> isAlphaNum c || c `elem` "-_=") cs

-- | Total header-token gate over the flattened pinned-parser option
-- list (vacuously true for no pragmas, as before).
-- See Note [Backpack standard recipe pragmas].
backpackPragmaOptionsAllowed :: [String] -> Bool
backpackPragmaOptionsAllowed opts =
  all (backpackPragmaTokenAllowed backpackTypecheckDeniedPragmaNames
         backpackAllowedPragmaOptions) opts

-- | Concrete-door variant of 'backpackPragmaOptionsAllowed'.
-- See Note [Backpack concrete MagicHash and UnboxedTuples].
backpackConcretePragmaOptionsAllowed :: [String] -> Bool
backpackConcretePragmaOptionsAllowed opts =
  all (backpackPragmaTokenAllowed backpackConcreteDeniedPragmaNames
         backpackConcreteAllowedPragmaOptions) opts

-- | Execution-adjacent extension names. These names are never
-- admitted positively by the command-line selection; they appear
-- here only so that an explicit @-XNo\<name>@ negation (which can
-- only disable) is recognised as inert by
-- 'backpackCliExtensionFlag'.
-- See Note [Backpack effective session gate].
backpackDeniedExtensionNames :: [String]
backpackDeniedExtensionNames =
  [ "CApiFFI", "Cpp", "ForeignFunctionInterface"
  , "GHCForeignImportPrim", "InterruptibleFFI", "JavaScriptFFI"
  , "MagicHash", "ParallelArrays", "QuasiQuotes"
  , "TemplateHaskell", "TemplateHaskellQuotes", "UnboxedSums"
  , "UnboxedTuples", "UnliftedDatatypes", "UnliftedFFITypes" ]

-- | Deny-by-default positive selection for @-X@ tokens on the
-- Backpack command line: exact membership in
-- 'backpackAllowedPragmaOptions', or a @-XNo@ negation of an
-- allowlisted or execution-adjacent name (a negation only ever
-- disables). Every other @-X@ token -- notably
-- @-XTemplateHaskell@, @-XQuasiQuotes@ and @-XCPP@ -- refuses.
-- Used by GhcdMain's Backpack door; other doors keep the broad
-- 'frontendFlag' vocabulary unchanged.
-- See Note [Backpack effective session gate].
backpackCliExtensionFlag :: String -> Bool
backpackCliExtensionFlag a
  | a `elem` backpackAllowedPragmaOptions = True
  | Just n <- stripPrefix "-XNo" a =
      n `elem` backpackDeniedExtensionNames
      || n `elem` map (drop 2) backpackAllowedPragmaOptions
  | otherwise = False

-- | Extensions enabled by the reviewed positive selection at
-- the pinned 'LangExt.Extension' level: the pinned default
-- edition closure, the allowlisted @Haskell2010@ edition
-- closure, and each allowlisted @-X@ extension.
-- See Note [Backpack effective session gate].
backpackAllowedExtensions :: [LangExt.Extension]
backpackAllowedExtensions =
  languageExtensions Nothing
  ++ languageExtensions (Just Haskell2010)
  ++ [ LangExt.AllowAmbiguousTypes, LangExt.ConstraintKinds
     , LangExt.DataKinds, LangExt.DatatypeContexts
     , LangExt.DefaultSignatures, LangExt.DuplicateRecordFields
     , LangExt.FlexibleContexts, LangExt.FlexibleInstances
     , LangExt.FunctionalDependencies, LangExt.GADTs
     , LangExt.ImpredicativeTypes, LangExt.IncoherentInstances
     , LangExt.KindSignatures, LangExt.MultiParamTypeClasses
     , LangExt.PatternSynonyms, LangExt.PolyKinds
     , LangExt.RankNTypes, LangExt.RoleAnnotations
     , LangExt.ScopedTypeVariables
     , LangExt.StandaloneKindSignatures, LangExt.TypeApplications
     , LangExt.TypeFamilies, LangExt.TypeOperators
     , LangExt.TypeSynonymInstances
       -- GHC.Driver.Flags.impliedXFlags also enables these for
       -- TypeFamilies/GADTs, TypeOperators and DuplicateRecordFields.
       -- They need not be accepted as independent user options.
     , LangExt.MonoLocalBinds, LangExt.ExplicitNamespaces
     , LangExt.DisambiguateRecordFields ]

-- | Concrete-door effective extensions: the shared list plus the
-- approved syntax extensions and their pinned implied
-- consequence. @UnboxedSums@ is effective-only (implied by
-- @UnboxedTuples@ in pinned @impliedXFlags@), never a user token;
-- @UnliftedDatatypes@ adds no new implied entry (its consequences
-- are already in the shared list), and pinned @impliedXFlags@ has
-- no @CApiFFI@ entry either, so @LangExt.CApiFFI@ is effective-only
-- here as syntax under the CApiFFI-gated no-foreign hooks, never a
-- CLI token.
-- See Note [Backpack concrete MagicHash and UnboxedTuples].
backpackConcreteAllowedExtensions :: [LangExt.Extension]
backpackConcreteAllowedExtensions =
  backpackAllowedExtensions
  ++ [ LangExt.MagicHash, LangExt.UnboxedTuples, LangExt.UnboxedSums
     , LangExt.UnliftedDatatypes, LangExt.CApiFFI ]

-- | Execution-adjacent extensions refused in an effective Backpack
-- session on either door, mirroring
-- 'backpackCommonDeniedPragmaNames' at the 'LangExt.Extension'
-- level: splices and quoting, preprocessing, prim foreign imports
-- and the other FFI-adjacent dialects, and parallel arrays. An
-- extension outside the reviewed lists above but also outside this
-- denied set is ordinary parser\/renamer\/typechecker syntax and
-- stands (Note [Backpack standard recipe pragmas]); anything the
-- pinned parser enables as a consequence of a denied extension is
-- refused here because the denied extension itself is enabled.
backpackDeniedExtensions :: [LangExt.Extension]
backpackDeniedExtensions =
  [ LangExt.TemplateHaskell, LangExt.TemplateHaskellQuotes
  , LangExt.QuasiQuotes, LangExt.Cpp, LangExt.GHCForeignImportPrim
  , LangExt.InterruptibleFFI, LangExt.JavaScriptFFI
  , LangExt.ParallelArrays, LangExt.UnliftedFFITypes ]

-- | Typecheck-door denied effective extensions: the common set
-- plus the concrete-only syntax extensions.
backpackTypecheckDeniedExtensions :: [LangExt.Extension]
backpackTypecheckDeniedExtensions =
  backpackDeniedExtensions
  ++ [ LangExt.CApiFFI, LangExt.MagicHash, LangExt.UnboxedTuples
     , LangExt.UnboxedSums, LangExt.UnliftedDatatypes ]

-- | Concrete-door denied effective extensions: the common set
-- only. @UnboxedSums@ stands effective-only here (implied by
-- @UnboxedTuples@), never as a user token.
backpackConcreteDeniedExtensions :: [LangExt.Extension]
backpackConcreteDeniedExtensions = backpackDeniedExtensions

-- Note [Backpack effective session gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The header-token gate alone is not sufficient: the parsed
-- command line (including any response-file expansion the
-- pinned parser performs) reaches the same 'DynFlags' that
-- 'doBackpack' inherits, and @-fno-code@\/'noBackend' disables
-- code output but not Template Haskell splice execution, plugin
-- loading, CPP or external preprocessor invocation. So
-- 'backpackSession' validates the /effective/ session twice
-- before 'initializeSessionPlugins' and 'doBackpack': once on
-- the command-line-parsed 'DynFlags', and once on the result of
-- simulating 'doBackpack''s own header application
-- ('parseDynamicFilePragma' over the recipe options).
-- 'backpackEffectiveDefects' refuses (deny-by-default) any
-- enabled extension outside 'backpackAllowedExtensions', any
-- language edition other than the default or @Haskell2010@,
-- any plugin specification (explicit @-fplugin@\/@-ffrontend-opt@,
-- external plugin specs, plugin packages), ghci scripts,
-- haddock options, a package environment, the @-F@
-- preprocessor general flag, or preprocessor/tool settings
-- (@-optP@\/@-optF@-family, @-pgmF@\/@-pgmP@-family) that differ
-- from the pre-parse defaults. No external program is ever
-- spawned by this door: a defect refuses before any plugin or
-- splice can run.
-- See Note [Backpack recipe pragma allowlist].

-- | Execution-capability defects of an effective Backpack
-- session, relative to the pre-parse defaults @df0@.
-- See Note [Backpack effective session gate].
backpackEffectiveDefects :: DynFlags -> DynFlags -> [String]
backpackEffectiveDefects =
  backpackEffectiveDefectsFor backpackAllowedExtensions
    backpackTypecheckDeniedExtensions

-- | Concrete-door variant of 'backpackEffectiveDefects'.
-- See Note [Backpack concrete MagicHash and UnboxedTuples].
backpackConcreteEffectiveDefects :: DynFlags -> DynFlags -> [String]
backpackConcreteEffectiveDefects =
  backpackEffectiveDefectsFor backpackConcreteAllowedExtensions
    backpackConcreteDeniedExtensions

backpackEffectiveDefectsFor :: [LangExt.Extension] -> [LangExt.Extension]
                            -> DynFlags -> DynFlags -> [String]
backpackEffectiveDefectsFor allowed denied df0 df = concat
  [ [ "extension " ++ show e
    | e <- EnumSet.toList (extensionFlags df)
    , e `notElem` allowed && e `elem` denied ]
  , [ "non-allowlisted language edition"
    | Just l <- [language df]
    , any (`elem` languageExtensions (Just l)) denied ]
  , [ "plugins"
    | not (null (pluginModNames df) && null (pluginModNameOpts df)
           && null (frontendPluginOpts df)
           && null (externalPluginSpecs df)
           && null (pluginPackageFlags df)) ]
  , [ "ghci scripts" | not (null (ghciScripts df)) ]
  , [ "haddock options" | isJust (haddockOptions df) ]
  , [ "package environment" | isJust (packageEnv df) ]
  , [ "preprocessor (-F)" | gopt Opt_Pp df && not (gopt Opt_Pp df0) ]
  , [ "preprocessor tool settings" | toolsChanged ]
  ]
  where
    ts = toolSettings df
    ts0 = toolSettings df0
    toolsChanged =
         toolSettings_opt_P ts /= toolSettings_opt_P ts0
      || toolSettings_opt_F ts /= toolSettings_opt_F ts0
      || toolSettings_opt_JSP ts /= toolSettings_opt_JSP ts0
      || toolSettings_opt_CmmP ts /= toolSettings_opt_CmmP ts0
      || toolSettings_pgm_F ts /= toolSettings_pgm_F ts0
      || fst (toolSettings_pgm_P ts) /= fst (toolSettings_pgm_P ts0)
      || fst (toolSettings_pgm_JSP ts) /= fst (toolSettings_pgm_JSP ts0)
      || fst (toolSettings_pgm_CmmP ts) /= fst (toolSettings_pgm_CmmP ts0)

-- Note [Backpack typecheck-only interface writing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned 'doBackpack' writes interfaces for an indefinite unit's
-- TcSession by inserting @Opt_WriteInterface@ only when the outer
-- backend satisfies @backendSupportsInterfaceWriting@, which is
-- 'False' for @noBackend@; a CompSession writes @.hi@ because its
-- (native) backend writes files. This door forces @noBackend@
-- before 'doBackpack', so both paths are off and intra-recipe
-- instantiation fails reading @<stem>.out\/<unit>\/<Mod>.hi@ unless
-- the argv already carries @-fwrite-interface@ (the upstream
-- @backpack_typecheck@ spelling; elaborated compile shapes carry
-- only the injected @-fno-code@). 'backpackSession' therefore
-- seeds @Opt_WriteInterface@ into the session default /before/
-- 'parseDynamicFlags' -- the same flag 'doBackpack' itself
-- inserts for a native outer backend, and the flag
-- @hscMaybeWriteIface@ forces simple-interface writing with.
-- Seeding pre-parse (never inserting after it, never gating on
-- raw argv) lets the pinned parser control precedence: it
-- expands response files and applies @-fwrite-interface@\/
-- @-fno-write-interface@ in order, last spelling wins, so an
-- explicit opt-out -- raw or via @\@args\@ -- turns the seeded
-- default off and stays fail-closed, while no spelling (the
-- elaborated shape) keeps it on. Backend and link stay forced
-- off, so this writes genuine typechecked interfaces into the
-- ephemeral @-outputdir@ only: no object code, no new flag
-- vocabulary, no counterfeit @.hi@.
-- See Note [Backpack typecheck-only door].
-- See Note [-fno-code mode] (pinned GHC.Driver.Downsweep).
backpackSession :: FilePath -> [String] -> G.Ghc ()
backpackSession recipe rest = do
  env0 <- getSession
  df0 <- G.getSessionDynFlags
  -- Match ghc/Main.hs for non-interactive compilation. Set the defaults
  -- before parsing the command line so an explicit -v0 remains quiet and
  -- an explicit -fno-write-interface (raw or response-file expanded)
  -- prevails over the seeded Opt_WriteInterface default.
  -- See Note [Backpack typecheck-only interface writing].
  (df1, files, _warns) <- G.parseDynamicFlags (hsc_logger env0)
                           (df0 { verbosity = 1
                                , generalFlags =
                                    EnumSet.insert Opt_WriteInterface (generalFlags df0) })
                           (map noLoc (recipe : rest))
  let (df3, sources, objects) = G.parseTargetFiles df1 (map unLoc files)
  when (map fst sources /= [recipe] || not (null objects)
        || outputFile_ df3 /= Nothing || dynOutputFile_ df3 /= Nothing) $
    liftIO (failBkp "want exactly the one .bkp recipe and no -o output")
  -- Effective-session gate on the command-line-parsed flags
  -- (response files already expanded by the pinned parser):
  -- refuse execution-capable settings before any plugin,
  -- splice, preprocessor or other external program can run.
  -- See Note [Backpack effective session gate].
  case backpackEffectiveDefects df0 df3 of
    (d : _) -> liftIO (failBkp ("refuses execution-capable effective "
                                ++ "Backpack session: " ++ d))
    [] -> pure ()
  -- See Note [Backpack typecheck-only interface writing]. The parsed
  -- generalFlags stand as-is: the seeded default was already applied
  -- (or turned off by the pinned parser) before this point.
  let dfForced = df3 { ghcMode = CompManager
                     , backend = noBackend
                     , ghcLink = NoLink }
  _ <- G.setSessionDynFlags dfForced
  liftIO $ initUniqSupply (initialUnique df3) (uniqueIncrement df3)
  G.handleSourceError
    (\e -> G.printException e >> liftIO (throwIO (ExitFailure 1)))
    (do
      (_pw, srcOpts) <- liftIO $ getOptionsFromFile (initParserOpts df3)
                          (supportedLanguagePragmas df3) recipe
      unless (backpackPragmaOptionsAllowed (map unLoc srcOpts)) $
        liftIO (failBkp "refuses flag-bearing pragmas in the .bkp recipe")
      -- Simulate 'doBackpack''s own header application and
      -- re-validate the resulting effective session before
      -- loading any plugin or entering 'doBackpack'.
      (dfEff, unhandled, _hw) <-
        parseDynamicFilePragma (hsc_logger env0) dfForced srcOpts
      unless (null unhandled) $
        liftIO (failBkp "refuses flag-bearing pragmas in the .bkp recipe")
      case backpackEffectiveDefects df0 dfEff of
        (d : _) -> liftIO (failBkp ("refuses execution-capable effective "
                                    ++ "Backpack session: " ++ d))
        [] -> pure ()
      initializeSessionPlugins
      doBackpack [recipe])
  where
    failBkp msg = ioError (userError ("nativeBackpackTypecheck: " ++ msg))

-- Note [NativeSession upstream exit semantics]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned @ghc\/Main.hs@ wraps its whole "do the business" dispatch
-- (make, one-shot, depend) in one 'handleSourceError': print the
-- exception pretty, then @exitWith (ExitFailure 1)@; its @doMake@
-- likewise exits 1 on a failed 'load' with no extra prose.  This
-- door used to reserve that treatment for the @-fno-code@ lane
-- only, so the generic lane flattened one-shot source errors
-- through 'show' into a @userError@ (losing caret snippets and
-- proper quotes, e.g. SafeLang07 / Roles12 @.hs-boot@ conflicts)
-- and appended a junk @compilation or linking failed@ line after
-- correctly logged @--make@ diagnostics (e.g. transitive
-- SafeHaskell trust failures).  Both lanes now take the upstream
-- path unconditionally; 'forceNoCode' only forces backend\/link.
-- See Note [NativeSession mode dispatch].
nativeSessionCore :: String -> Bool -> FilePath -> [String] -> IO ()
nativeSessionCore label forceNoCode libdir args
  | null libdir = failWith "empty libdir"
  | null args = failWith "empty argv (no targets)"
  | otherwise = do
      let checked = G.handleSourceError
                      (\e -> G.printException e >> liftIO exitFailure)
                      session
      r <- try (G.runGhc (Just libdir) checked) :: IO (Either SomeException ())
      case r of
        Left e | Just code <- (fromException e :: Maybe ExitCode) -> throwIO code
        Left e -> case fromException e :: Maybe IOException of
          Just ioe -> throwIO ioe
          Nothing -> failWith (show e)
        Right () -> pure ()
  where
    failWith msg = ioError (userError (label ++ ": " ++ msg))

    session = do
      env0 <- getSession
      df0 <- G.getSessionDynFlags
      -- Pinned ghc/Main.hs locates every argv token "on the
      -- commandline" before 'parseDynamicFlags' and reports the
      -- returned dynamic-flag warnings exactly once via
      -- 'printOrThrowDiagnostics' (see Note [Dynamic flag warnings
      -- are printed once, never synthesized] in MstgCapture): a
      -- deprecated flag warns at that location, and its -Werror
      -- form throws a 'SourceError' through 'handleSourceError'
      -- above instead of being silently dropped.  The parsed
      -- flags stand as-is (no wholesale default or optimisation
      -- reset); recipe tokens apply verbatim on top of df0.
      (df1, files, dynWarns) <- G.parseDynamicFlags (hsc_logger env0) df0
                                   (map (mkGeneralLocated "on the commandline") args)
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
      liftIO $ printOrThrowDiagnostics
        (setLogFlags (hsc_logger env0) (initLogFlags df3))
        (initPrintConfig df3) (initDiagOpts df3) (GhcDriverMessage <$> dynWarns)
      when (exAbiHash ex && (mode /= OneShot || exCompileOnly ex || not (null objects))) $
        liftIO (failWith "--abi-hash requires module names only")
      case mode of
        MkDepend -> doMkDependHS (map fst sources)
        CompManager -> do
          targets <- initMake sources
          unless (null targets) $ do
            mapM (\(file, phase) -> G.guessTarget file Nothing phase) targets >>= G.setTargets
            res <- load LoadAllTargets
            -- Diagnostics already logged by 'load'; exit 1 silently,
            -- exactly like upstream @doMake@.  See Note
            -- [NativeSession upstream exit semantics].
            unless (G.succeeded res) $ liftIO exitFailure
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
