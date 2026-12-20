-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GADTs #-}
-- | Pinned GHC frontend shared by the unified driver and in-tree pipeline.
-- Capture post-unarisation STG before GHC emits native code.
module GHC.Driver.MstgCapture
  ( captureDriverSources
  , captureExecutableSources
  , CaptureMode (..)
  , captureWith
  , captureWithStaging
  , BmstgStagingOverride
  , runCapture
  , bmstgAbsentNamespace
  ) where

import Control.Exception (AsyncException (HeapOverflow), Exception, IOException, SomeException, bracket, fromException, throwIO, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, group, intercalate, isPrefixOf, isSuffixOf, nub, sort, sortBy, sortOn, stripPrefix)
import qualified Data.ByteString as BS
import qualified Data.Map as Map
import qualified Data.Set as Set
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory, getTemporaryDirectory, listDirectory, removePathForcibly, renameFile)
import System.Environment (getProgName, lookupEnv)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath ((</>), isAbsolute, splitExtension, takeDirectory)
import System.Posix.Files
  ( FileStatus, fileMode, fileOwner, getFileStatus, getSymbolicLinkStatus
  , groupExecuteMode, groupReadMode
  , groupWriteMode, intersectFileModes, isDirectory, nullFileMode
  , otherExecuteMode, otherReadMode, otherWriteMode, unionFileModes )
import System.Posix.Temp (mkdtemp)
import System.Posix.User (getEffectiveUserID)
import MstgAst
  ( MstgAlt (..)
  , MstgArg (..)
  , MstgBinder (..)
  , MstgBind (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRhs (..)
  , jvm25Profile
  )
import MstgBridge (renameShadowedLocals)
import MstgCodec (binaryMagic, freezeBinary, stringToUtf8, thawBinary, utf8ToString)
import MstgLint (LintError, enforceLintBoundary, lintMessage, lintScope)
import StgToMstg (StgInput (..), exportMstgModule)
import qualified GHC as G
import GHC.Data.OsPath (unsafeEncodeUtf)
import GHC.Driver.Config.Finder (initFinderOpts)
import GHC.Driver.Env
  ( hsc_FC, hsc_HUE, hsc_all_home_unit_ids, hsc_dflags, hsc_home_unit, hsc_home_unit_maybe, hsc_hooks, hsc_logger, hsc_tmpfs
  , hscSetActiveUnitId, hscSetFlags, mainModIs, setModuleGraph )
import GHC.Data.Graph.Directed (SCC (..))
import GHC.Driver.Downsweep (downsweepThunk, summariseFile)
import qualified GHC.Driver.Make as Make
import GHC.Driver.Messager (Messager, batchMsg, batchMultiMsg)
import GHC.Iface.Recomp (CompileReason (MustCompile), RecompileRequired (NeedsRecompile))
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (getSession, modifySession, pushLogHookM)
import GHC.Driver.Pipeline (compileOne', runPhase)
import GHC.Unit.Home.ModInfo (emptyHomeModInfoLinkable)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Phases (Phase)
import GHC.Driver.Session.Units (initMulti)
import GHC.ResponseFile (escapeArgs)
import qualified Data.List.NonEmpty as NE
import GHC.Driver.Session
  ( DumpFlag (Opt_D_dump_cmm_from_stg)
  , DynFlags (..)
  , GeneralFlag (..)
  , GhcMode (..)
  , allNonDeprecatedFlags
  , flagSuggestions
  , gopt
  , gopt_set
  , gopt_unset
  , pgm_L
  )
import GHC.Settings (ToolSettings (toolSettings_pgm_L))
import GHC.Platform (Platform)
import GHC.StgToCmm.Config (stgToCmmOmitIfPragmas, stgToCmmPlatform, stgToCmmThisModule)
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types (LambdaFormInfo (..), ModuleLFInfos)
import GHC.Builtin.Names (ptrTyConKey)
import GHC.Builtin.Types (unitTy)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep (Type, scaledThing)
import GHC.Types.Basic (TopLevelFlag (TopLevel))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Id.Info (RecSelParent (..), recSelParentName)
import GHC.Types.ForeignCall (CCallConv (..), CCallTarget (..), CExportSpec (..), Safety (..))
import GHC.Types.Name (Name, isExternalName, isFieldName, nameModule_maybe, nameOccName, nameSrcSpan)
import GHC.Types.Name.Occurrence
  ( OccName
  , fieldOcc_maybe
  , isDataConNameSpace
  , isTcClsNameSpace
  , isTvNameSpace
  , isVarNameSpace
  , occNameSpace
  , occNameString
  )
import GHC.Types.Unique (getUnique, hasKey)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.Name.Reader (GlobalRdrElt, greName, isLocalGRE, isRecFldGRE)
import GHC.Types.SourceFile (HscSource (..))
import GHC.Types.SrcLoc (getLoc, leftmost_smallest, mkGeneralLocated, srcSpanFileName_maybe, unLoc)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Unit.Module (HasModule (..), Module, mkModuleName, moduleName, moduleNameString, moduleUnit)
import GHC.Unit.Types (unitString)
import GHC.Unit.Finder (FinderOpts (..), initFinderCache, mkHomeModLocation)
import GHC.Unit.Module.Graph
  ( ModuleGraph, ModuleGraphNode (..), ModuleNodeInfo (ModuleNodeCompile, ModuleNodeFixed)
  , NodeKey (NodeKey_Module)
  , mapMG, mgLookupModule, mgModSummaries, mgNodeUnitId, mgReachable, mgReachableLoop
  , mkModuleEdge, mkModuleGraph
  , mkNodeKey, moduleNodeInfoHscSource, moduleNodeInfoLocation, moduleNodeInfoModule, msKey )
import GHC.Unit.Module.Location (ModLocation (..), ml_hi_file, ml_hs_file, ml_obj_file)
import GHC.Unit.Module.ModSummary
  ( ModSummary, isTemplateHaskellOrQQNonBoot, ms_hsc_src, ms_hspp_opts, ms_location, ms_mod, ms_mod_name, ms_srcimps, ms_textual_imps )
import PkgCasHash (sha256, toHexLower)
import GHC.Core.Reduction (Reduction (..))
import GHC.Core.Type (dropForAlls, splitFunTys, splitTyConApp_maybe)
import GHC.Data.Bag (Bag)
import GHC.Data.FastString (unpackFS)
import GHC.Hs.Binds (LHsBinds)
import GHC.Hs.Decls (CImportSpec (..), ForeignDecl (..), ForeignExport (..), ForeignImport (..), LForeignDecl)
import GHC.Hs.Extension (GhcRn, GhcTc)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.Tc.Errors.Types
  ( ArgOrResult (..), BadRecordUpdateReason (MultiplePossibleParents)
  , IllegalForeignTypeReason (..), TcRnMessage (..), TcRnMessageDetailed (..) )
import GHC.Tc.Gen.Foreign (normaliseFfiType, tcForeignExports', tcForeignImports')
import GHC.Tc.Utils.Monad (TcM, addErrTc, setSrcSpanA)
import GHC.Tc.Utils.TcType (tcSplitIOType_maybe)
import qualified GHC.Data.Stream as Stream
import qualified GHC.StgToCmm as StgToCmm
import GHC.Utils.Outputable (pdoc, ppr, text, (<+>))
import GHC.Utils.TmpFs (TempDir (..))
import GHC.Utils.Misc (nubSort)
import GHC.Utils.Panic (GhcException (..), assertPpr, throwGhcExceptionIO)
import GHC.Version (cProjectVersion)
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Config.Logger (initLogFlags)
import GHC.Driver.Errors (printOrThrowDiagnostics)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage, GhcTcRnMessage))
import GHC.Types.Error
  ( MessageClass (MCDiagnostic, MCDump), Severity (SevError)
  , emptyMessages, errMsgSpan, getMessages, isEmptyMessages, mkMessages
  , mkUnknownDiagnostic )
import GHC.Utils.Logger
  ( DumpFormat (FormatCMM), defaultLogActionWithHandles, logHasDumpFlag
  , pushLogHook, putDumpFileMaybe, setLogFlags )
import System.IO (IOMode (WriteMode), hFlush, hPutStr, stderr, withFile)
import System.IO.Error (isDoesNotExistError)
import GHC.Types.SourceError (SourceError (..), throwErrors)

-- Note [Capture driver sources]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Use GHC's module graph to check capture completeness. File names are
-- insufficient for nested modules, and imports can add more home modules.
-- Keep artifacts in a private directory even on a failed load. With -j,
-- several workers may publish results concurrently. Sort by module name
-- before returning so scheduling cannot affect link order.
captureDriverSources
  :: FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> IO (Either String [MstgModule])
captureDriverSources = captureWith Library (const (pure ()))

-- Note [GHC owns IO startup]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Preserve the pinned frontend's root for executable builds. Its :Main.main
-- calls runMainIO around the user action. Libraries can declare a module
-- Main without an IO entry, so they suppress that demand. Neither mode links
-- native objects: the target backend consumes the captured STG.
captureExecutableSources
  :: FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> IO (Either String [MstgModule])
captureExecutableSources = captureWith Executable (const (pure ()))

-- Note [No-link graph report]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'NoLinkWithGraph' is the production '--make -c' session. It keeps
-- the executable Main check ('mainModuleNameIs' from the parsed
-- flags, the same value 'Executable' uses) and still passes '-no-link'.
-- One 'GHC.depanalE' graph and one 'Make.load'' cover both an ordinary
-- chain and an hs-boot cycle; upsweep already linearises the cycle, so
-- there is no second load and no fabricated Linking step or total.
-- On success the callback runs once. Its first argument lists every
-- source path, including boot files, for output alias checks. Only
-- the second argument controls archive membership. Each 'HsSrcFile' is reported
-- from that graph, never its '.hs-boot' twin: the source path GHC
-- recorded, the module name (the name STG capture stores), and the
-- transitive 'HsSrcFile' dependencies. 'mgReachableLoop' is the loop
-- graph 'getLinkDeps' uses; 'allReachable' omits the root, so the
-- module name is added in front. The root list names the explicit
-- bare @-c@ @.hs-boot@ roots (empty on the explicit @--make@ lane):
-- only those summaries may be one-shot compiled when the load
-- skipped them (see Note [One-shot compile for explicit .hs-boot roots]).
-- Object, interface and temp paths stay in the scratch session. Only
-- the batch messager sees locations rebuilt by 'mkHomeModLocation',
-- with the user object directory or with none (object beside the
-- source, '.o-boot' for a boot file).
-- Note [Library graph report]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'LibraryWithGraph' is 'Library' plus the graph report: it keeps
-- Library's suppressed main demand (@:Main@) and plain messager
-- (no reserved link step), and reports the pinned graph exactly
-- as 'ExecutableWithGraph' does.  The direct door under a
-- @-working-dir@ captures in this mode so the caller can guard
-- the graph's actual home sources before using the modules,
-- without changing what a library capture means (a library may
-- declare @Main@ with no IO entry).
data CaptureMode
  = Library
  | Executable
  | LibraryWithGraph (Maybe FilePath -> [FilePath] -> [(FilePath, String, [String])] -> IO () -> IO ())
  | ExecutableWithGraph (Maybe FilePath -> [FilePath] -> [(FilePath, String, [String])] -> IO () -> IO ())
  | NoLinkWithGraph (Maybe FilePath) [FilePath] ([FilePath] -> [(FilePath, String, [String])] -> [(FilePath, String, BS.ByteString)] -> IO ())
  | AutoWithGraph (Maybe FilePath -> [FilePath] -> [(FilePath, String, [String])] -> IO () -> IO ())

-- Note [Auto-link graph report]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'AutoWithGraph' is the production bare @--make@ no-@-o@ session:
-- one depanal graph and one 'Make.load'' decide, from the pinned
-- graph alone, whether the build links. It keeps 'Executable''s
-- main check, projects object paths like 'NoLinkWithGraph' (no
-- user object directory: the driver refuses one on this lane), and
-- reserves the final link progress step exactly when a main module
-- is in the graph -- so a failed @Main@ compilation still prints
-- the upstream denominator including the link node, while the
-- driver runs the reported announce action only after a successful
-- publish (never a fabricated Linking line on failure). The
-- callback receives the main source (or 'Nothing'), every graph
-- source path, the no-link rows, and that announce action. With no
-- main, no link step is reserved and the driver publishes the
-- per-root no-link artifacts from the same single load.

-- Note [Flag-parse GhcExceptions are reported, not refused]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Driver.Session.parseDynamicFlagsFull' reports flag errors
-- (including incompatible Safe Haskell modes combined from LANGUAGE
-- pragmas) by throwing a 'GhcException' -- 'UsageError' via
-- 'errorsToGhcException', 'CmdLineError' for unsupported way
-- combinations -- not a 'SourceError', so 'handleSourceError' in
-- 'runCaptureWith' cannot see them. Upstream @ghc@ renders exactly these
-- in its 'defaultErrorHandler' (@handleGhcException@ branch) as
-- @progName: show ge@ (resp. @<command line>: show ge@) on stderr and
-- exits 1; 'show' on 'UsageError' already appends GHC's short usage
-- line. Supply any unreported message to the CLI callback. Library
-- callers still receive the original exception through finishCapture.
--
-- Note [Dynamic flag warnings are printed once, never synthesized]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'parseDynamicFlags' returns the dynamic flag warnings produced
-- by the pinned parser ('warnsToMessages' over the consistency,
-- Safe Haskell and command-line warnings, already filtered by the
-- parsed warning flags: a suppressed warning is absent, a
-- @-Werror@ warning is already a fatal-severity envelope).
-- Discarding that component drops the first diagnostic of stock
-- @ghc@ runs that use a deprecated dynamic flag, while every
-- later dump still prints.  Mirror pinned @ghc/Main.hs@ instead:
-- report exactly those messages once, through
-- 'printOrThrowDiagnostics', with a logger carrying the parsed
-- log flags, the parsed diagnostic options and the parsed print
-- config.  Nothing is synthesized here and no second printer is
-- added.  On the @-Werror@ path that pinned call throws a
-- 'SourceError' instead of printing; the session is first set to
-- the parsed flags so the existing 'handleSourceError' reporter
-- in 'runCaptureWith' ('printException' over the session
-- logger and flags) prints it exactly once and takes the normal
-- failure path.  Stock @ghc@ additionally merges its static
-- flag warnings at this point; this capture parses no static
-- flags of its own, so only the dynamic component is reported.
--
-- Note [Already reported load failures]
-- The batch messager has printed GHC's diagnostics when load' returns
-- Failed. The command line should exit with failure at that point.
-- Library callers still need the structured outcome and must never
-- exit their process. Run the caller's failure action outside 'try'
-- so an ExitCode is not mistaken for an internal capture exception.
-- Neither preflight errors nor failures in the STG hook use this path.
-- Note [Working-dir preflight offsets once, never chdir]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The real capture path keeps @-working-dir@ in @flags@ and
-- raw source/include spellings, so pinned GHC offsets them
-- exactly once in-session (targets, @-i@ imports) and
-- @qGetPackageRoot@ returns the effective dir.  Only this
-- module's own filesystem probes -- the 'captureWith'
-- existence preflight, the boot-only/boot-sibling
-- summarise+canonicalise steps, and
-- 'verifyPrivateHiDeps' source searches (which read
-- @importPaths@ directly, bypassing the pinned Finder) --
-- need actual paths, so they offset raw spellings once via
-- 'captureOffset' for probing/error spelling only.  The
-- effective dir mirrors pinned @hasArg setWorkingDirectory@
-- (last wins; pair, @=@ and glued spellings).  Absolute
-- paths are never offset, exactly as pinned
-- @augmentByWorkingDirectory@.  The @NoLinkWithGraph@ bare
-- boot-root list is the exception: GhcdMain passes actuals
-- there for canonical identity, so boot lanes never offset
-- it.  No working-dir is the identity throughout.
captureWorkingDir :: [String] -> Maybe String
captureWorkingDir = go Nothing
  where
    go acc [] = acc
    go _acc ("-working-dir" : v : rest) = go (Just v) rest
    go acc (f : rest)
      | Just v <- stripPrefix "-working-dir=" f = go (Just v) rest
      | Just v <- stripPrefix "-working-dir" f
      , not (null v) = go (Just v) rest
      | otherwise = go acc rest

-- Note [MHU frozen unit groups in capture]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The production compiler (GhcdMain) appends each validated MHU
-- unit's frozen tokens to the capture flags between private
-- begin/end markers.  They are extracted here, before
-- 'parseDynamicFlags' (which knows no @-unit@ mode flag), validated
-- fail-closed below, then frozen again with 'escapeArgs' into
-- private scratch response files that only this session passes to
-- pinned @initMulti@ -- the call @ghc/Main.hs@ @doMake@ makes.  No
-- user unit file is opened here, no token names a tool, plugin,
-- output path or package database, and targets are Haskell sources
-- or module names only (native/link unit modes refuse before
-- @initMulti@ could compile a foreign file).  The targets
-- @initMulti@ returns are guessed with their own unit ids, so one
-- depanal graph and one load produce GHC's exact multi-unit
-- progress.  Marker groups are a capture-internal encoding: the
-- adapter -> GhcdMain argv markers never reach 'parseDynamicFlags'.
mhuBeginMarker, mhuEndMarker :: String
mhuBeginMarker = "--ghc-jvm-mhu-unit-begin"
mhuEndMarker = "--ghc-jvm-mhu-unit-end"

-- | Split capture flags into frozen MHU unit token groups (in
-- order) and the remaining session flags.  Malformed groups
-- (nested begin, stray end, empty group, missing end) are 'Left'.
-- | True when well-formed frozen MHU groups are present (the
-- no-source lane: units define their own roots).
mhuPresent :: [String] -> Bool
mhuPresent flags = case mhuUnitsOf flags of
  (Right (_ : _), _) -> True
  _ -> False

mhuUnitsOf :: [String] -> (Either String [[String]], [String])
mhuUnitsOf = go [] []
  where
    go units rest [] = (Right (reverse units), reverse rest)
    go _units _rest (x : xs) | x == mhuEndMarker =
      (Left "capture: stray MHU unit end marker", xs)
    go units rest (x : xs) | x == mhuBeginMarker = collect units rest [] xs
    go units rest (x : xs) = go units (x : rest) xs
    collect _units _rest _acc [] =
      (Left "capture: MHU unit group is missing its end marker", [])
    collect units rest acc (x : xs)
      | x == mhuEndMarker =
          if null acc
            then (Left "capture: empty MHU unit group", xs)
            else go (reverse acc : units) rest xs
      | x == mhuBeginMarker =
          (Left "capture: nested MHU unit group", xs)
      | otherwise = collect units rest (x : acc) xs

mhuUnitIdOf :: [String] -> String
mhuUnitIdOf = go "main"
  where
    go acc [] = acc
    go _acc ("-this-unit-id" : v : rest) = go (mhuStripQuotes v) rest
    go acc (t : rest)
      | Just v <- stripPrefix "-this-unit-id=" t = go (mhuStripQuotes v) rest
      | otherwise = go acc rest

mhuStripQuotes :: String -> String
mhuStripQuotes v = case v of
  ('"' : rest) -> unquote '"' rest v
  ('\'' : rest) -> unquote '\'' rest v
  _other -> v
  where
    unquote q rest orig = case reverse rest of
      (c : revRest) | c == q -> reverse revRest
      _other2 -> orig

mhuOkUnitId :: String -> Bool
mhuOkUnitId v = case mhuStripQuotes v of
  (c : cs) -> (mhuIsUpper c || mhuIsLower c || mhuIsDigit c || c == '_')
              && all (\x -> mhuIsUpper x || mhuIsLower x || mhuIsDigit x
                            || x == '_' || x == '.' || x == '+' || x == '-') cs
  [] -> False
  where
    mhuIsUpper c = c >= 'A' && c <= 'Z'
    mhuIsLower c = c >= 'a' && c <= 'z'

mhuOkModule :: String -> Bool
mhuOkModule v = case mhuSplitOn '.' v of
  [] -> False
  segs -> all okSeg segs
  where
    okSeg (c : cs) = (c >= 'A' && c <= 'Z')
                     && all (\x -> (x >= 'A' && x <= 'Z') || (x >= 'a' && x <= 'z')
                                   || (x >= '0' && x <= '9') || x == '_' || x == '\'') cs
    okSeg [] = False

mhuOkReexport :: String -> Bool
mhuOkReexport v = case words v of
  [m] -> mhuOkModule m
  [m, "as", n] -> mhuOkModule m && mhuOkModule n
  _ -> False

mhuBadExts :: [String]
mhuBadExts = [".c", ".o", ".a", ".so", ".dylib", ".dll", ".obj", ".bc", ".s"]

-- | The only separate-operand flags a frozen unit may carry into
-- 'initMulti' (see Note [MHU frozen unit groups in capture]):
-- the exact bounded grammar mirroring the adapter door.  Pair
-- flags also admit the exact @flag=value@ form with identical
-- operand validation; glued no-@=@ spellings refuse.  @-I@ and
-- @-optP@ are attached-only (pinned Prefix); bare @-i@ is the
-- pinned reset.  @-package-name@, @-base-unit-id@,
-- @-ignore-package@ and @-haddock-opts@ are absent by design.
mhuUnitPairFlags :: [String]
mhuUnitPairFlags =
  [ "-this-unit-id", "-this-package-name", "-package", "-package-id"
  , "-hide-package", "-trust", "-distrust", "-reexported-module"
  , "-hidden-module", "-working-dir" ]

mhuUnitNoargFlags :: [String]
mhuUnitNoargFlags =
  [ "-i", "-fhide-source-paths", "-hide-all-packages", "-Wall"
  , "-Werror", "-Wmissing-home-modules" ]

mhuUnitIRefusePrefixes :: [String]
mhuUnitIRefusePrefixes =
  [ "-interactive-print", "-ignore-package", "-include-pkg-deps"
  , "-include-cpp-deps", "-ignore-dot-ghci" ]

-- | Boot packages a frozen @-package-id@ operand may name beside a
-- sibling home unit (mirrors the adapter's boot-unit gate).
mhuBootPackages :: [String]
mhuBootPackages =
  [ "jvm-boot", "template-haskell", "bytestring", "ghc-prim", "ghc"
  , "ghc-bignum", "stm", "containers", "array", "binary"
  , "deepseq", "directory", "exceptions", "filepath", "ghc-boot"
  , "ghc-boot-th", "ghc-heap", "ghc-internal", "mtl", "parsec"
  , "pretty", "process", "text", "time", "transformers", "unix", "base" ]

mhuIsDigit :: Char -> Bool
mhuIsDigit c = c >= '0' && c <= '9'

mhuIsVerbosity :: String -> Bool
mhuIsVerbosity t = case stripPrefix "-v" t of
  Just ds -> not (null ds) && all mhuIsDigit ds
  Nothing -> False

mhuSplitOn :: Char -> String -> [String]
mhuSplitOn sep = foldr (\c acc -> case acc of
  [] -> [[c]]
  (s : ss) | c == sep -> ([] : s : ss) | otherwise -> (c : s) : ss) []

mhuOkTarget :: String -> Bool
mhuOkTarget t
  | any (`isSuffixOf` t) [".hs-boot", ".lhs", ".hs"] =
      case t of
        (c : _) | c == '-' || c == '@' || c == '/' -> False
        _ -> not (null t)
             && all (\p -> not (null p) && p /= "..") (mhuSplitOn '/' t)
             && any (\ext -> length t > length ext && ext `isSuffixOf` t)
                  [".hs-boot", ".lhs", ".hs"]
  | otherwise = mhuOkModule t

mhuOkWorkingDir :: String -> Bool
mhuOkWorkingDir v =
  case v of
    (c : _) | c == '-' || c == '/' -> False
    [] -> False
    _ -> not (any (\c -> c <= ' ' || c == '\127') v)
         && all okComp (mhuSplitOn '/' v)
  where
    okComp (c : cs) = (mhuIsDigit c || (c >= 'A' && c <= 'Z')
                       || (c >= 'a' && c <= 'z') || c == '_')
                      && all (\x -> mhuIsDigit x || (x >= 'A' && x <= 'Z')
                                    || (x >= 'a' && x <= 'z') || x == '_'
                                    || x == '.' || x == '-') cs
    okComp [] = False

mhuSkipSpaces :: String -> String
mhuSkipSpaces = dropWhile (== ' ')

mhuModChars :: Char -> Bool
mhuModChars c = mhuIsDigit c || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
                || c == '_' || c == '\'' || c == '.'

-- | One renaming item: a module, optionally @as@ a module.
mhuParseItem :: String -> Maybe String
mhuParseItem s =
  let (mname, rest) = span mhuModChars (mhuSkipSpaces s)
  in if not (mhuOkModule mname)
       then Nothing
       else case mhuSkipSpaces rest of
         ('a' : 's' : after)
           | mhuStartsSpace after ->
               let (aname, rest2) = span mhuModChars (mhuSkipSpaces after)
               in if mhuOkModule aname then Just rest2 else Nothing
         other -> Just other

mhuParseItems :: String -> Maybe String
mhuParseItems s = case mhuParseItem s of
  Nothing -> Nothing
  Just rest -> case mhuSkipSpaces rest of
    (',' : more) -> mhuParseItems more
    other -> Just other

-- | Pinned renaming suffixes: @(with Mod as Mod, ...)@ and
-- @with (Mod as Mod, ...)@, nothing after the closing paren.
mhuOkSuffix :: String -> Bool
mhuOkSuffix s = case mhuSkipSpaces s of
  ('(' : rest) -> mhuFinishSuffix (mhuParseItems (mhuStripWithInside rest))
  ('w' : 'i' : 't' : 'h' : rest)
    | mhuStartsSpace rest ->
        case mhuSkipSpaces rest of
          ('(' : inner) -> mhuFinishSuffix (mhuParseItems inner)
          _ -> False
  _ -> False

mhuStartsSpace :: String -> Bool
mhuStartsSpace (c : _) = c == ' '
mhuStartsSpace [] = False

mhuStripWithInside :: String -> String
mhuStripWithInside wil@('w' : 'i' : 't' : 'h' : rest)
  | mhuStartsSpace rest = mhuSkipSpaces rest
  | otherwise = wil
mhuStripWithInside other = other

mhuFinishSuffix :: Maybe String -> Bool
mhuFinishSuffix Nothing = False
mhuFinishSuffix (Just rest) = case mhuSkipSpaces rest of
  (')' : after) -> null (mhuSkipSpaces after)
  _ -> False

mhuOkHead :: [String] -> String -> Bool
mhuOkHead heads v =
  let (headName, tailName) = span (\c -> c /= ' ' && c /= '(' && c /= ')') v
  in headName `elem` heads
     && (null tailName || mhuOkSuffix tailName)

-- | Fail-closed validation of frozen MHU unit tokens at the point
-- of use (see Note [MHU frozen unit groups in capture]).  Unknown
-- tokens refuse: nothing outside the bounded grammar above ever
-- reaches 'initMulti'.
validateMhuUnits :: [[String]] -> Either String ()
validateMhuUnits units = case concatMap (checkUnit siblingIds) units of
  [] -> Right ()
  (e : _) -> Left e
  where
    siblingIds = map mhuUnitIdOf units
    checkUnit sids toks =
      let (errs, ntargets) = go toks
      in if null errs && ntargets == 0
           then ["capture: MHU unit needs at least one Haskell target"]
           else errs
      where
        go :: [String] -> ([String], Int)
        go [] = ([], 0)
        go (t : ts)
          | null t || any (\c -> c < ' ' || c == '\127') t =
              (["capture: MHU unit token refused: " ++ t], 0)
          | t `elem` mhuUnitNoargFlags || mhuIsVerbosity t =
              go ts
          | t `elem` mhuUnitPairFlags = case ts of
              [] -> (["capture: MHU unit flag needs a value: " ++ t], 0)
              (v : rest) ->
                let (es, n) = go rest
                in (checkOperand t v ++ es, n)
          | Just (flag, v) <- eqForm t =
              let (es, n) = go ts
              in (checkOperand flag v ++ es, n)
          | any (`isPrefixOf` t) mhuUnitIRefusePrefixes =
              (["capture: MHU unit token refused: " ++ t], 0)
          | Just suf <- stripPrefix "-optP" t, okAttached suf =
              go ts
          | Just suf <- stripPrefix "-I" t, okAttached suf =
              go ts
          | Just suf <- stripPrefix "-i" t, okAttached suf =
              go ts
          | "-" `isPrefixOf` t || "+" `isPrefixOf` t
            || "@" `isPrefixOf` t =
              (["capture: MHU unit token refused (outside the bounded "
                ++ "unit grammar): " ++ t], 0)
          | mhuOkTarget t =
              let (es, n) = go ts in (es, n + 1)
          | otherwise =
              (["capture: MHU unit refuses target (want a Haskell "
                ++ "source or module name): " ++ t], 0)
        okAttached (c : _) = c /= '=' && c /= '@'
        okAttached [] = False
        eqForm t =
          case [ (f, drop (length f + 1) t)
               | f <- mhuUnitPairFlags
               , Just _ <- [stripPrefix (f ++ "=") t] ] of
            (x : _) -> Just x
            [] -> Nothing
        checkOperand flag v
          | null v || any (\c -> c < ' ' || c == '\127') v
            || "@" `isPrefixOf` v =
              ["capture: MHU unit token refused: " ++ v]
          | flag == "-this-unit-id" =
              if mhuOkUnitId v then []
              else ["capture: MHU unit refuses unit id: " ++ v]
          | flag == "-this-package-name" =
              if mhuOkPackageName v then []
              else ["capture: MHU unit refuses package name: " ++ v]
          | flag == "-package-id" =
              if mhuOkHead (sids ++ mhuBootPackages) v then []
              else ["capture: MHU unit refuses package id: " ++ v]
          | flag == "-package" =
              if mhuOkHead mhuBootPackages v then []
              else ["capture: MHU unit refuses package: " ++ v]
          | flag `elem` ["-hide-package", "-trust", "-distrust"] =
              if v `elem` mhuBootPackages then []
              else ["capture: MHU unit refuses " ++ flag ++ ": " ++ v]
          | flag == "-reexported-module" =
              if mhuOkReexport v then []
              else ["capture: MHU unit refuses reexported module: " ++ v]
          | flag == "-hidden-module" =
              if mhuOkModule v then []
              else ["capture: MHU unit refuses hidden module: " ++ v]
          | flag == "-working-dir" =
              if mhuOkWorkingDir v then []
              else ["capture: MHU unit refuses working dir: " ++ v]
          | otherwise =
              ["capture: MHU unit token refused: " ++ flag]
        mhuOkPackageName v = case v of
          (c : cs) -> (mhuIsDigit c || (c >= 'A' && c <= 'Z')
                       || (c >= 'a' && c <= 'z') || c == '_')
                      && all (\x -> mhuIsDigit x || (x >= 'A' && x <= 'Z')
                                    || (x >= 'a' && x <= 'z') || x == '_'
                                    || x == '.' || x == '+' || x == '-') cs
          [] -> False


-- | @initMulti@ lint backstop: no object inputs and no
-- non-Haskellish targets survive into a frozen MHU unit.
lintMhuUnit :: DynFlags -> [(String, Maybe Phase)] -> [String] -> [String] -> IO ()
lintMhuUnit _df srcs objs _ld = do
  let bad = objs ++ [s | (s, _) <- srcs, any (`isSuffixOf` s) mhuBadExts]
  unless (null bad) $
    ioError (userError ("capture: MHU unit refuses non-Haskell targets: "
                        ++ unwords bad))

captureOffset :: Maybe String -> FilePath -> FilePath
captureOffset Nothing p = p
captureOffset (Just wd) p
  | isAbsolute p = p
  | otherwise = wd </> p

captureWith
  :: CaptureMode -> (Maybe String -> IO ()) -> FilePath -> String -> [String] -> [FilePath] -> [FilePath]
  -> IO (Either String [MstgModule])
captureWith = captureWithOverride Nothing

-- | As 'captureWith', but every private-cache artifact is written
-- under the caller-owned staging directory of the override
-- instead of the computed final namespace, and only when that
-- computed namespace exactly matches the override's expected
-- canonical final directory (see Note [Deferred boot-index
-- validation on the fresh private lane]).  Nothing is created
-- in the final namespace; the caller publishes the staging
-- directory by rename only after its own validation succeeds.
captureWithStaging
  :: BmstgStagingOverride -> CaptureMode -> (Maybe String -> IO ()) -> FilePath -> String -> [String] -> [FilePath] -> [FilePath]
  -> IO (Either String [MstgModule])
captureWithStaging override = captureWithOverride (Just override)

captureWithOverride
  :: Maybe BmstgStagingOverride -> CaptureMode -> (Maybe String -> IO ()) -> FilePath -> String -> [String] -> [FilePath] -> [FilePath]
  -> IO (Either String [MstgModule])
captureWithOverride mStaging mode onLoadFailure libdir optArg flags includes sources
  | optArg `notElem` ["-O0", "-O1", "-O2"] =
      pure (Left ("capture: unsupported optimization flag " ++ optArg ++ " (want -O0, -O1 or -O2)"))
  | null libdir =
      pure (Left "capture: empty libdir (want the pinned GHC libdir)")
  | null sources && not (mhuPresent flags) =
      pure (Left "capture: no source files (want at least one .hs path)")
  | otherwise = do
      settingsThere <- doesFileExist (libdir </> "settings")
      if not settingsThere
        then pure (Left ("capture: no settings file at " ++ (libdir </> "settings")
          ++ " (libdir does not match the pinned GHC)"))
        else do
          -- See Note [Working-dir preflight offsets once, never
          -- chdir]: probes (and their error spelling) use the
          -- actual offset-once paths; the session below still
          -- receives the raw spellings above.
          let actual = captureOffset (captureWorkingDir flags)
          missing <- filterM (fmap not . doesFileExist . actual) (nub sources)
          case missing of
            (m : _) -> pure (Left ("capture: source not found: " ++ actual m))
            [] -> do
              badDir <- filterM (fmap not . doesDirectoryExist . actual) includes
              case badDir of
                (d : _) -> pure (Left ("capture: include directory not found: " ++ actual d))
                [] -> do
                  -- See Note [Auto-link graph report]. The missing-file
                  -- check may share probes. Bare --make must preserve
                  -- repeated targets so GHC can report a duplicate before
                  -- loading anything. Other capture APIs accept a set.
                  let roots = case mode of
                        AutoWithGraph _ -> sources
                        Library -> nub sources
                        Executable -> nub sources
                        LibraryWithGraph _ -> nub sources
                        ExecutableWithGraph _ -> nub sources
                        NoLinkWithGraph _ _ _ -> nub sources
                  tmp <- getTemporaryDirectory
                  bracket (mkdtemp (tmp </> "ghc-capture-")) removePathForcibly
                    (runCaptureWith mode onLoadFailure libdir optArg flags includes roots mStaging)

-- | The shared capture core: one 'G.runGhc' session over actual target
-- paths with every artifact isolated under @scratch@. The caller owns
-- @scratch@ (the public door removes it; 'compileInTreeModules' keeps
-- it under its caller-owned @tmpRoot@).
runCapture
  :: FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> FilePath
  -> IO (Either String [MstgModule])
runCapture libdir optArg flags includes sources scratch =
  runCaptureWith Library (const (pure ())) libdir optArg flags includes sources Nothing scratch

runCaptureWith
  :: CaptureMode -> (Maybe String -> IO ()) -> FilePath -> String -> [String] -> [FilePath] -> [FilePath] -> Maybe BmstgStagingOverride -> FilePath
  -> IO (Either String [MstgModule])
runCaptureWith mode onLoadFailure libdir optArg flags includes sources mStaging scratch = do
  let objDir = scratch </> "obj"
      hiDirS = scratch </> "hi"
      hieDirS = scratch </> "hie"
      stubDirS = scratch </> "stub"
      dumpDirS = scratch </> "dump"
      tmpDirS = scratch </> "tmp"
  forM_ [objDir, hiDirS, hieDirS, stubDirS, dumpDirS, tmpDirS]
    (createDirectoryIfMissing True)
  let allIncludes = nub (includes ++ map takeDirectory sources)
      -- See Note [MHU frozen unit groups in capture]: marker
      -- groups are stripped before the session parse; the
      -- remaining flags are exactly the pre-MHU dynFlags.
      (mhuResult, dynFlags) = mhuUnitsOf
        ([optArg, "-no-link", "-v0"] ++ flags
         ++ ["-i" ++ d | d <- allIncludes])
      -- Dependency analysis may throw a SourceError before the batch
      -- messager runs. Render it with the active session's language,
      -- colour and diagnostic flags, then use the normal failure path.
      reportSourceError err = do
        -- See Note [Local field diagnostics in a resident compiler].
        G.printException (orderFieldDiagnostics err)
        pure (G.Failed, [], [], sources)
  outcome <- try (G.runGhc (Just libdir) $ G.handleSourceError reportSourceError $ do
    -- Note [Final STG and binary stdout]
    -- GHC's default dump action sends a titled dump to MCDump on
    -- stdout unless -ddump-to-file selected a file. This driver may
    -- already be streaming an artifact there. Keep the pinned renderer
    -- and file selection, changing only the handle for in-stream dumps
    -- in sessions that request Final STG. Progress and diagnostics keep
    -- their normal channels. The hook lives only in this runGhc session.
    -- See Note [Native Cmm diagnostics on JVM no-link builds].
    -- The explicit native dump selector is confined to file-output
    -- compilation. Keep the default stdout there for dump consumers.
    if "-ddump-stg-final" `elem` dynFlags
       || ("-ddump-cmm-from-stg" `elem` dynFlags && "-fasm" `notElem` dynFlags)
      then pushLogHookM $ \previous opts cls -> case cls of
        MCDump -> defaultLogActionWithHandles stderr stderr opts cls
        _ -> previous opts cls
      else pure ()
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    -- Malformed MHU marker groups refuse before any flag parse.
    checkedMhuUnits <- either (liftIO . ioError . userError) pure mhuResult
    -- See Note [Dynamic flag warnings are printed once, never synthesized].
    -- Use the same provenance as the pinned driver. GHC attaches the
    -- option's span to deprecation warnings and their -Werror form.
    let commandLine = map (mkGeneralLocated "on the commandline") dynFlags
    (df1, leftover, dynWarns) <- G.parseDynamicFlags (hsc_logger env0) df0 commandLine
    unless (null leftover) $ do
      let leftovers = map G.unLoc leftover
      -- See Note [rtsopt150 malformed joined -rtsopts mode diagnostic].
      if any isMalformedRtsoptsFlag leftovers
        then liftIO (throwGhcExceptionIO (UsageError (concatMap unknownFlagText leftovers)))
        else liftIO (ioError (userError ("unexpected GHC flags: " ++ show leftovers)))
    liftIO (initUniqSupply (initialUnique df1) (uniqueIncrement df1))
    -- See Note [Pinned executable unlit].
    literate <- liftIO (resolveCaptureUnlit libdir (pgm_L df0) df1)
    -- See Note [Checked BMSTG cache beside the real .hi]: the cache
    -- is enabled only by the explicit private testsuite-adapter
    -- env (validated shape, private namespace) on the supported
    -- production lanes, and only with no custom output dirs.
    -- Ambient or malformed values neutralize to no cache.
    eligibleLane <- liftIO (resolveBmstgCacheStaged mStaging libdir optArg flags includes
      (case mode of
         AutoWithGraph _ -> True
         NoLinkWithGraph Nothing _ _ -> True
         _ -> False)) >>= either (liftIO . ioError . userError) pure
    let cacheLane = case eligibleLane of
          Just _ | not (any isCustomDirToken flags) -> True
          _ -> False
        -- The BMSTG cache is keyed by module name: same-named
        -- modules of different home units would alias, so the
        -- MHU lane never takes it (modules are captured live).
        cacheCfg = case eligibleLane of
          Just cfg | cacheLane && null checkedMhuUnits -> Just cfg
          _ -> Nothing
    let df2 = literate
          -- See Note [GHC owns IO startup].
          { mainModuleNameIs = case mode of
              Library -> mkModuleName ":Main"
              -- See Note [Library graph report].
              LibraryWithGraph _ -> mkModuleName ":Main"
              Executable -> mainModuleNameIs df1
              ExecutableWithGraph _ -> mainModuleNameIs df1
              -- See Note [No-link graph report].
              NoLinkWithGraph _ _ _ -> mainModuleNameIs df1
              -- See Note [Auto-link graph report].
              AutoWithGraph _ -> mainModuleNameIs df1
          -- See Note [Checked BMSTG cache beside the real .hi]:
          -- cache lanes redirect @.hi@/@.o@ into the stable private
          -- per-test namespace (never beside the user sources) so a
          -- later one-shot process finds the real @.hi@ GHC's own
          -- freshness check decides on. All other lanes keep the
          -- per-run scratch redirect.
          , objectDir = case cacheCfg of
              Just cfg -> Just (bcObjDir cfg)
              Nothing -> Just objDir
          , hiDir = case cacheCfg of
              Just cfg -> Just (bcHiDir cfg)
              Nothing -> Just hiDirS
          -- T23492: with ide info requested GHC writes the real
          -- .hie in-session (extract_renamed_stuff); honour its own
          -- placement (user -hiedir, else beside the source) instead
          -- of stranding it in the scratch dir this bracket removes.
          , hieDir = if gopt Opt_WriteHie df1
                       then hieDir df1 else Just hieDirS
          , stubDir = Just stubDirS
          , dumpDir = if gopt Opt_DumpToFile df1 then dumpDir df1 else Just dumpDirS
          , tmpDir = TempDir tmpDirS
          }
    -- See Note [Bytecode for home splice dependencies].
    -- See Note [Checked BMSTG cache beside the real .hi]: cache
    -- lanes drop forced recompilation so GHC's @.hi@ hash check
    -- genuinely decides freshness; every other lane is unchanged.
    _ <- G.setSessionDynFlags
      (if cacheLane
         then gopt_set df2 Opt_UseBytecodeRatherThanObjects
         else gopt_set (gopt_set df2 Opt_ForceRecomp) Opt_UseBytecodeRatherThanObjects)
    -- See Note [Dynamic flag warnings are printed once, never synthesized].
    liftIO $ printOrThrowDiagnostics
      (setLogFlags (hsc_logger env0) (initLogFlags df1))
      (initPrintConfig df1) (initDiagOpts df1) (GhcDriverMessage <$> dynWarns)
    -- See Note [MHU frozen unit groups in capture]: with frozen
    -- units the pinned initMulti session defines the targets
    -- (each with its own unit id); command-line sources are the
    -- empty lane (units define their own roots, exactly like
    -- doMake).  Without units this is the unchanged single-unit
    -- guess.
    targets <- if null checkedMhuUnits
      then mapM (\f -> G.guessTarget f Nothing Nothing) sources
      else do
        either (liftIO . ioError . userError) pure
          (validateMhuUnits checkedMhuUnits)
        specs <- liftIO $ forM (zip [(0 :: Int) ..] checkedMhuUnits)
          $ \(i, toks) -> do
              let p = scratch </> ("mhu-unit-" ++ show i ++ ".rsp")
              -- Close before initMulti expands the response file:
              -- lazy writeFile in-process has no flush guarantee.
              withFile p WriteMode (\h -> hPutStr h (escapeArgs toks) >> hFlush h)
              pure ("@" ++ p)
        case NE.nonEmpty specs of
          Nothing -> liftIO (ioError (userError
                     "capture: MHU lane needs at least one unit"))
          Just neSpecs -> do
            unitSrcs <- initMulti neSpecs lintMhuUnit
            mapM (\(src, uid, phase) -> G.guessTarget src uid phase)
              unitSrcs
    G.setTargets targets
    -- See Note [Same-module checked local ccall export binding].
    foreignRows <- liftIO (newIORef [])
    installForeignHooks foreignRows
    -- See Note [Bare -c literate ProgramError transport]: the bare
    -- single-.lhs lane, and only that lane, carries its sole source
    -- (actual spelling, offset once for -working-dir) to the phase
    -- hook; every other lane passes 'Nothing' and keeps the pinned
    -- enveloped diagnostics untouched.
    let bareLhsSource = case mode of
          NoLinkWithGraph _ bareRoots _
            | [src] <- sources, not (null bareRoots),
              ".lhs" `isSuffixOf` src ->
                Just (captureOffset (captureWorkingDir flags) src)
          _ -> Nothing
    installNoAsmPhaseHook bareLhsSource
    pending <- liftIO (newIORef [])
    failures <- liftIO (newIORef [])
    -- Recorded frontend options are exactly the tokens the driver
    -- forwarded for the GHC session (never -j/-package* plumbing);
    -- see Note [Upstream runner flags (flags43)] in GhcdMain.
    installCaptureHook optArg (filter isFrontendFlag flags) foreignRows pending failures
    messager <- batchMessager
    -- See Note [No-link graph report]. Depanal and the upsweep share
    -- this messager so a boot cycle is not printed from scratch paths.
    let logMessager = case mode of
          NoLinkWithGraph userOdir _ _ ->
            \env idx recomp node ->
              messager env idx recomp (projectObjectPath userOdir env node)
          -- See Note [Auto-link graph report]: projected like the
          -- no-link lane (no user object directory on this lane).
          AutoWithGraph _ ->
            \env idx recomp node ->
              messager env idx recomp (projectObjectPath Nothing env node)
          Library -> messager
          -- See Note [Library graph report].
          LibraryWithGraph _ -> messager
          Executable -> messager
          ExecutableWithGraph _ -> messager
    -- See Note [Stock one-shot for bare boot-only roots].
    bootOnlySummaries <- compileBootOnlyRoots mode (hiDir df1) sources optArg flags cacheCfg scratch
    -- See Note [Verified dependencies in one-shot archives].
    let supplied = maybe [] id bootOnlySummaries
        suppliedKeys = Map.fromList
          [(ms_mod_name ms, NodeKey_Module (msKey ms))
          | ms <- supplied, ms_hsc_src ms == HsSrcFile]
        homeEdges ms = map (uncurry mkModuleEdge) $ nub
          [ (level, key) | (level, _, lname) <- ms_textual_imps ms
                , Just key <- [Map.lookup (unLoc lname) suppliedKeys] ]
        bootOnlyGraph = mkModuleGraph
          [ ModuleNode (homeEdges ms) (ModuleNodeCompile ms) | ms <- supplied ]
    (depErrs, graph0) <- case bootOnlySummaries of
                           Just _ -> pure (emptyMessages, bootOnlyGraph)
                           Nothing -> G.depanalE mkUnknownDiagnostic (Just logMessager) [] False
    (graph, privateByteCodeProviders) <-
      either (liftIO . ioError . userError) pure (spliceGraph graph0)
    -- Note [Implicit-output link progress in capture]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- Capture always runs '-no-link', so the pinned downsweep adds
    -- no LinkNode and 'Make.load'' upsweep counts only module nodes:
    -- its messager would print '[1 of 3]' for a three-module link.
    -- Reserve the final progress step only when a main module was
    -- found. The driver receives the session's real messager action
    -- for that step. It runs only after successful JAR publication.
    -- No native linker action is requested.
    session0 <- getSession
    let mainSummary = do
          _ <- hsc_home_unit_maybe session0
          mgLookupModule graph (mainModIs (hsc_HUE session0))
    linkTotalRef <- liftIO (newIORef (0 :: Int))
    -- NoLinkWithGraph does not reserve a link step: '-c' prints the
    -- module total 'Make.load'' computed, including boot nodes.
    let loadMessager = case mode of
          ExecutableWithGraph _
            | Just _ <- mainSummary ->
                \env idx recomp node -> do
                  writeIORef linkTotalRef (snd idx + 1)
                  messager env (fst idx, snd idx + 1) recomp node
          -- See Note [Auto-link graph report]: reserve the link
          -- step iff the graph has a main, through the projected
          -- messager so module lines match the no-link lane.
          AutoWithGraph _
            | Just _ <- mainSummary ->
                \env idx recomp node -> do
                  writeIORef linkTotalRef (snd idx + 1)
                  logMessager env (fst idx, snd idx + 1) recomp node
          AutoWithGraph _ -> logMessager
          NoLinkWithGraph _ _ _ -> logMessager
          Library -> messager
          -- See Note [Library graph report]: no reserved link step.
          LibraryWithGraph _ -> messager
          Executable -> messager
          ExecutableWithGraph _ -> messager
    -- See Note [Private splice bytecode progress].
    let reportingMessager env idx recomp node
          | Set.member (mkNodeKey node) privateByteCodeProviders =
              loadMessager
                (hscSetFlags
                  (gopt_unset (hsc_dflags env) Opt_ByteCodeAndObjectCode) env)
                idx recomp node
          | otherwise = loadMessager env idx recomp node
    res <- case bootOnlySummaries of
             Just _ -> pure G.Succeeded
             Nothing -> Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just reportingMessager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    -- Note [Implicit output follows the pinned module graph]
    -- Match GHC.Driver.Make.guessOutputFile using the selected home
    -- unit, including -main-is. A file's basename need not name its
    -- module and the main source need not be an explicit root. Pass
    -- all source locations to the output guard, including dependencies
    -- and boot files. Keep paths out of serialized, replayable MSTG.
    held0 <- liftIO (readIORef pending)
    failed0 <- liftIO (readIORef failures)
    -- See Note [Checked BMSTG cache beside the real .hi]: on a
    -- successful cache-lane load, persist each captured module's
    -- sealed BMSTG and fill each module GHC found up to date
    -- (never captured by the hook) from its verified cache.
    (held, failed) <-
      case (cacheCfg, G.succeeded res, null failed0) of
        (Just cfg, True, True) ->
          liftIO (applyBmstgCache cfg optArg flags graph held0)
        _ -> pure (held0, failed0)
    let graphUnits = nub
            [ unitString (moduleUnit (ms_mod ms))
            | ms <- mgModSummaries graph
            , ms_hsc_src ms == HsSrcFile ]
        qualifiedName ms
          | length graphUnits > 1 =
              unitString (moduleUnit (ms_mod ms)) ++ ":"
              ++ moduleNameString (ms_mod_name ms)
          | otherwise = moduleNameString (ms_mod_name ms)
        required =
          [ qualifiedName ms
          | ms <- mgModSummaries graph
          , ms_hsc_src ms == HsSrcFile
          ]
        payload = (res, held, failed, required)
    -- Shared by 'LibraryWithGraph', 'ExecutableWithGraph' and
    -- 'AutoWithGraph': report
    -- the graph-selected main, every graph source, the no-link
    -- rows, and the genuine link announce action. The driver runs
    -- announce only after a successful publish.
    let reportGraph report = do
          session <- getSession
          let mainPath = do
                _ <- hsc_home_unit_maybe session
                node <- mgLookupModule graph (mainModIs (hsc_HUE session))
                ml_hs_file (moduleNodeInfoLocation node)
              graphPaths = graphSourcePaths graph
          recordedTotal <- liftIO (readIORef linkTotalRef)
          -- Make.load' has applied guessOutputFile. The same messager
          -- formats the LinkNode with the selected main, unit, verbosity
          -- and output channel used for the preceding Compiling lines.
          active <- G.getSessionDynFlags
          let total = if recordedTotal > 0 then recordedTotal else length graphPaths + 1
              deps = map (NodeKey_Module . msKey) (mgModSummaries graph)
              announce = messager session (total, total) (NeedsRecompile MustCompile)
                           (LinkNode deps (homeUnitId_ active))
          liftIO (report mainPath graphPaths (sourceGraphReport (not (null checkedMhuUnits)) graph) announce)
    case mode of
      Library -> pure ()
      Executable -> pure ()
      -- See Note [Library graph report].
      LibraryWithGraph report -> reportGraph report
      ExecutableWithGraph report -> reportGraph report
      AutoWithGraph report -> reportGraph report
      -- See Note [No-link graph report]. Same graph 'Make.load'' just
      -- used; skip the callback when capture will refuse.
      NoLinkWithGraph _ bareBootRoots report
        | Right _ <- finishCapture (Right payload) -> do
            -- See Note [One-shot compile for explicit .hs-boot roots]:
            -- the --make load skips isolated boot summaries, so compile
            -- the missing explicit bare -c roots one-shot in scratch
            -- before reading rows (explicit --make roots pass none).
            compileMissingBootRoots bareBootRoots graph
            -- See Note [No-link graph report]: boot interfaces are
            -- read inside the scratch bracket, before the session
            -- hi dir is removed; an unreadable .hi-boot yields no
            -- row (empty bytes) so the driver refuses, never fakes.
            boots <- bootInterfaceRows graph
            liftIO (report (graphSourcePaths graph) (sourceGraphReport (not (null checkedMhuUnits)) graph) boots)
      NoLinkWithGraph _ _ _ -> pure ()
    pure payload
    ) :: IO (Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])], [String]))
  -- See Note [Flag-parse GhcExceptions are reported, not refused].
  case outcome of
    -- See Note [Capture heap limits].
    Left ex | Just HeapOverflow <- fromException ex ->
      onLoadFailure (Just "heap overflow: use +RTS -M<size> to increase maximum heap size")
    -- See Note [One-shot diagnostics before ghcExit].
    Left ex | Just ReportedOneShotFailure <- fromException ex ->
      onLoadFailure Nothing
    -- See Note [Bare -c literate ProgramError transport].
    Left ex | Just (BareUnlitProgramError msg) <- fromException ex ->
      onLoadFailure (Just msg)
    Left ex -> case fromException ex of
      Just ge@(UsageError _) -> do
        prog <- getProgName
        onLoadFailure (Just (prog ++ ": " ++ show ge))
      Just ge@(CmdLineError _) ->
        onLoadFailure (Just ("<command line>: " ++ show ge))
      _ -> pure ()
    -- See Note [Already reported load failures].
    Right (G.Failed, _, [], _) -> onLoadFailure Nothing
    Right _ -> pure ()
  pure (finishCapture outcome)

-- Note [Capture heap limits]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The outer try around runGhc also catches a real RTS heap limit.
-- Mirror the HeapOverflow arm of GHC.defaultErrorHandler through
-- the CLI failure callback before finishCapture renders the exception
-- as a generic refusal. Library callers keep their original Left.
-- Match the exception constructor so a source diagnostic containing
-- the same words keeps its location, severity and error code.

-- Note [Pinned executable unlit]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The split GHC 9.14 oracle puts unlit in e4-host-ghc/bin, while
-- settings names $topdir/../bin/unlit. The installed libdir can itself
-- be a symlink. Resolve the tool from the same canonical toolchain,
-- never from the source directory or a PATH search. Preserve a working
-- default, explicit GHC overrides and the normal missing-tool error.
resolveCaptureUnlit :: FilePath -> String -> DynFlags -> IO DynFlags
resolveCaptureUnlit libdir configured df
  | pgm_L df /= configured = pure df
  | otherwise = do
      present <- doesFileExist configured
      if present then pure df else do
        root <- takeDirectory <$> canonicalizePath libdir
        let sibling = root </> "e4-host-ghc" </> "bin" </> "unlit"
        available <- doesFileExist sibling
        pure $ if available
          then df {toolSettings = (toolSettings df) {toolSettings_pgm_L = sibling}}
          else df

-- | Neutralize downstream native object\/assembler phases since STG was
-- already captured in memory (zero external @clang@\/@as@\/@ld@ spawns).
-- Note [Bytecode for home splice dependencies]
-- Capture stops before assembly, so a linkable pointing at the pipeline's
-- nominal .s output cannot serve a splice. Ask GHC to use its interpreter
-- and produce bytecode alongside the ordinary STG path for dependencies
-- of splice modules. Downsweep can omit the extra bytecode on hosts where
-- it expects to be able to load ordinary objects. We never have those
-- objects. Retain the STG hook in the same load so that we neither run a
-- splice twice nor lose the target code for a provider.
-- Note [Splice providers on cyclic graphs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mgReachable' reads 'mg_graph', built by pinned 'mkTransDeps' with
-- the DAG-only 'graphReachability', which diverges on a cyclic
-- graph. An unresolved import cycle through a Template Haskell
-- consumer therefore hung capture here, before 'Make.load'' could
-- diagnose it. Gate on the pinned SCCs first:
-- 'Make.topSortModuleGraph False graph Nothing' preserves hs-boot
-- nodes, so a resolved @{-# SOURCE #-}@ cycle is acyclic there and
-- only a genuinely unresolved cycle yields 'CyclicSCC'. Evaluating
-- the guard forces the SCC spine to the first cycle or the end of
-- the list, so the 'mgReachable' branch runs only after a full
-- acyclic traversal. On a cycle, return the graph unchanged and
-- let pinned GHC itself diagnose it in 'Make.load''; no custom
-- diagnostic is invented and the interpreter refusal above keeps
-- its precedence.
-- Note [Private splice bytecode progress]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @spliceGraph@ privately adds @Opt_ByteCodeAndObjectCode@ to
-- providers lacking it, and the upsweep installs @ms_hspp_opts@
-- as the reporting env, so pinned @showModMsg@ would append
-- @interpreted@ where stock prints plain @( P.hs, P.o )@.
-- It also returns those providers' 'NodeKey's; the
-- @reportingMessager@ wrapper reports them through an env copy
-- with the flag unset.  An explicit flag (session or
-- @OPTIONS_GHC@, already in @ms_hspp_opts@) is user-owned and
-- keeps the suffix.  Compilation graph and other output are
-- unchanged; no progress text is synthesized or filtered.
spliceGraph :: ModuleGraph -> Either String (ModuleGraph, Set.Set NodeKey)
spliceGraph graph
  | null consumers = Right (graph, Set.empty)
  | any (gopt Opt_ExternalInterpreter . ms_hspp_opts) summaries =
      Left "capture: Template Haskell requires the in-process interpreter"
  | hasCycle = Right (graph, Set.empty)
  | otherwise = do
      providers <- Set.unions <$> mapM dependencies consumers
      let isProvider ms =
            ms_hsc_src ms == HsSrcFile && Set.member (key ms) providers
          enable ms
            | isProvider ms =
                ms { ms_hspp_opts = gopt_set (gopt_set (ms_hspp_opts ms)
                       Opt_WriteIfSimplifiedCore) Opt_ByteCodeAndObjectCode }
            | otherwise = ms
          privatelyMarked = Set.fromList
            [ key ms | ms <- summaries, isProvider ms
            , not (gopt Opt_ByteCodeAndObjectCode (ms_hspp_opts ms)) ]
      pure (mapMG enable graph, privatelyMarked)
  where
    summaries = mgModSummaries graph
    consumers = filter isTemplateHaskellOrQQNonBoot summaries
    key = NodeKey_Module . msKey
    hasCycle = any isCyclicSCC (Make.topSortModuleGraph False graph Nothing)
    isCyclicSCC scc = case scc of
      AcyclicSCC _ -> False
      CyclicSCC _ -> True
    dependencies ms = case mgReachable graph (key ms) of
      Just nodes -> Right (Set.delete (key ms) (Set.fromList (map mkNodeKey nodes)))
      Nothing -> Left "capture: missing splice module in dependency graph"

-- Note [Bare -c literate ProgramError transport]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Stock bare @ghc -c file.lhs@ (no @--make@) is one-shot: a failed
-- literate preprocessor reaches the driver as a bare
-- @ProgramError@, printed with no location.  This capture
-- summarises through the pinned downsweep, whose
-- @GHC.Driver.Pipeline.preprocess@ handler wraps that same
-- @ProgramError@ in a plain envelope at the synthetic span
-- @file:1:1@ -- exactly what stock @--make@ prints, and exactly
-- what stock one-shot never prints.  So on the bare
-- single-source @.lhs@ lane only (see the 'bareLhsSource' gate at
-- the hook install site: 'NoLinkWithGraph' with bare roots, one
-- source, @.lhs@ suffix), the existing phase hook intercepts
-- @T_Unlit@ before that wrapper exists: a @ProgramError@ from
-- 'runPrior' on that very input file is rethrown as the scoped
-- internal 'BareUnlitProgramError' carrying the original message.
-- That type is neither a 'GhcException' (the preprocess handler
-- catches only those) nor a 'SourceError', so the pinned wrapper
-- never sees it; the downsweep funnels it out as an exception to
-- the outcome handler in 'runCaptureWith', which prints the
-- message bare via @onLoadFailure@.  Nothing is identified by
-- diagnostic text, filtered, rendered or stripped of a location:
-- the envelope is simply never created on this lane.  Every
-- other phase, file, lane and exception -- explicit @--make@,
-- multi-root, non-matching inputs, non-@ProgramError@
-- @GhcException@s -- keeps the pinned enveloped rendering.
newtype BareUnlitProgramError = BareUnlitProgramError String

instance Show BareUnlitProgramError where
  show (BareUnlitProgramError msg) = msg

instance Exception BareUnlitProgramError

installNoAsmPhaseHook :: Maybe FilePath -> G.Ghc ()
installNoAsmPhaseHook bareLhs = do
  env <- getSession
  let prior = runPhaseHook (hsc_hooks env)
      runPrior :: TPhase a -> IO a
      runPrior tp = case prior of
        Nothing -> runPhase tp
        Just (PhaseHook h) -> h tp
      -- See Note [Bare -c literate ProgramError transport]: only a
      -- 'ProgramError' from the prior 'T_Unlit' run on the gated
      -- sole source is transported; all else is rethrown as-is.
      runUnlit :: FilePath -> IO FilePath -> IO FilePath
      runUnlit inp act = case bareLhs of
        Nothing -> act
        Just src -> do
          r <- (try act :: IO (Either GhcException FilePath))
          case r of
            Left (ProgramError msg) -> do
              same <- sameFile inp src
              if same
                then throwIO (BareUnlitProgramError (show (ProgramError msg)))
                else throwGhcExceptionIO (ProgramError msg)
            Left ge -> throwIO ge
            Right f -> pure f
      sameFile :: FilePath -> FilePath -> IO Bool
      sameFile a b = do
        ca <- (try (canonicalizePath a) :: IO (Either IOException FilePath))
        cb <- (try (canonicalizePath b) :: IO (Either IOException FilePath))
        pure (case (ca, cb) of
                (Right x, Right y) -> x == y
                _ -> a == b)
      hooked :: TPhase a -> IO a
      hooked tp = case tp of
        T_LlvmOpt _ _ f -> pure f
        T_LlvmLlc _ _ f -> pure f
        T_LlvmMangle _ _ f -> pure f
        T_LlvmAs _ _ _ _ f -> pure f
        T_As _ _ _ _ f -> pure f
        T_MergeForeign _ _ f _ -> pure f
        T_Unlit pipeEnv hscEnv inp ->
          runUnlit inp (runPrior (T_Unlit pipeEnv hscEnv inp))
        _ -> runPrior tp
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {runPhaseHook = Just (PhaseHook hooked)}})

-- Note [Effect-only RTS foreign imports must be IO]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC's 'checkForeignRes' admits a pure (non-IO) result for ordinary
-- @foreign import ccall@ declarations. That is wrong for the effect-only
-- RTS entries 'getProgArgv' and 'setNumCapabilities': both mutate or
-- observe RTS-global state through the running fiber, so their production
-- legs require the erased @State#@ token that only an @IO@ result carries
-- through desugaring. A pure declaration erases that token away and used
-- to be accepted here, reaching STG lowering tokenless. Refuse it at
-- typechecking, before STG erasure, via 'tcForeignImportsHook': delegate
-- to 'tcForeignImports'' unchanged, then inspect each GhcTc declaration's
-- normalized type (the same 'normaliseFfiType' + 'splitFunTys' pipeline
-- @tcFImport@ uses). Matching is on the C label of the static target, never
-- on source text or the Haskell binder, so alias declarations are refused
-- too. Genuine @IO@ results pass, including a newtype (or synonym) whose
-- normalized head is @IO@, and pure imports of every other label pass
-- untouched. The check is scoped to these two labels: it never disables
-- @realWorld#@ or pure FFI in general.
installForeignHooks :: IORef [ForeignRow] -> G.Ghc ()
installForeignHooks rows =
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e)
    { tcForeignImportsHook = Just (checkedTcForeignImports rows)
    , tcForeignExportsHook = Just (checkedTcForeignExports rows)
    }})

-- | Delegate to GHC's own foreign-import typechecking unchanged, then
-- refuse pure declarations of the effect-only RTS labels in
-- 'effectOnlyForeignLabels'.
checkedTcForeignImports
  :: IORef [ForeignRow]
  -> [LForeignDecl GhcRn]
  -> TcM ([Id], [LForeignDecl GhcTc], Bag GlobalRdrElt)
checkedTcForeignImports rows decls = do
  (ids, tcDecls, gres) <- tcForeignImports' decls
  mapM_ checkEffectOnlyForeign tcDecls
  mapM_ (collectForeignImportRow rows) tcDecls
  pure (ids, tcDecls, gres)

-- | Delegate to GHC's own foreign-export typechecking unchanged
-- ('tcForeignExports'': the checked @ForeignExport.fd_name@ is the
-- true stable wrapper 'Id' minted by @mkStableIdFromName@, never a
-- name guessed from the C label), then record one typed export row
-- per static export in the per-capture store.
checkedTcForeignExports
  :: IORef [ForeignRow]
  -> [LForeignDecl GhcRn]
  -> TcM (LHsBinds GhcTc, [LForeignDecl GhcTc], Bag GlobalRdrElt)
checkedTcForeignExports rows decls = do
  (binds, tcDecls, gres) <- tcForeignExports' decls
  mapM_ (collectForeignExportRow rows) tcDecls
  pure (binds, tcDecls, gres)

-- | The effect-only RTS entries whose production legs consume the
-- running fiber through the erased @State#@ token.
effectOnlyForeignLabels :: [String]
effectOnlyForeignLabels = ["getProgArgv", "setNumCapabilities"]

-- | Refuse one GhcTc foreign import whose C label is effect-only and
-- whose normalized result type is not @IO@. Foreign exports and imports
-- of any other label (or target shape) are out of scope and pass.
checkEffectOnlyForeign :: LForeignDecl GhcTc -> TcM ()
checkEffectOnlyForeign decl = case unLoc decl of
  ForeignImport {fd_name = binder, fd_fi = CImport _ _ _ _ (CFunction (StaticTarget _ lbl _ _))}
    | unpackFS lbl `elem` effectOnlyForeignLabels ->
        setSrcSpanA (getLoc decl) $ do
          (Reduction _ normTy, _) <- normaliseFfiType (idType (unLoc binder))
          let (_, resTy) = splitFunTys (dropForAlls normTy)
          case tcSplitIOType_maybe resTy of
            Just _ -> pure ()
            Nothing -> addErrTc (TcRnIllegalForeignType (Just Result) IOResultExpected)
  _ -> pure ()

-- Note [Same-module checked local ccall export binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pure-JVM capture has no C symbol @fin@ for an ordinary
-- @foreign import ccall safe "fin"@ whose definition is the
-- same-module @foreign export ccall fin@ in this module: the old
-- pruned dump kept the @foreign-static "ccall" "safe" "fin"@ site
-- but lost the checked @$fstable@ wrapper binder, so nothing bound
-- the call to the Haskell definition. This lane now proves the
-- same-module link at the pinned frontend and rewrites the MSTG
-- site to the reserved internal convention
-- @MForeignStatic "ghcjvm-local-ccall" "safe" symbol True@ with the
-- stable export identity as an explicit leading 'MVarArg', before
-- any pruning, so the existing MSTG\/BMSTG codec retains the
-- dependency with no format change. Lint, lowering and the RTS
-- legs for the reserved convention are separate owners.
--
-- Rows are collected per capture (one 'IORef' created in
-- 'runCaptureWith', threaded through both hooks; no globals) and
-- keyed by the exact 'Module' including its unit. A row is an
-- import or export declaration already checked by GHC itself
-- ('tcForeignImports'' \/ 'tcForeignExports''), carrying the
-- 'normaliseFfiType' normal form of the signature type typed by
-- the checked @fd_name@ binder. For exports that binder is the
-- true stable wrapper 'Id' from @tcFExport@; linking never guesses
-- a binder name from the C label (no suffix aliasing).
--
-- At STG capture (after 'exportMstgModule', before lint\/pruning)
-- a label exported and imported in the same module must prove:
-- exactly one eligible export row and one eligible import row
-- (export: static @ccall@; import: static function @ccall safe@),
-- 'eqType' signatures of exactly @Ptr a -> Ptr b -> IO ()@, and a
-- unique exact top-level STG binder whose unique is the export
-- row's stable 'Id', with the name-derived external identity
-- 'StgToMstg' assigns it. Each matching MSTG
-- site must have the original payload @[addr, addr, void]@ with
-- empty physical result reps and no result tycon. Any conflict,
-- duplicate, unsupported shape or missing\/ambiguous binder fails
-- the whole capture closed; there is no native fallback. Labels
-- with no same-module export (ordinary C imports) and exports
-- with no same-module import (ordinary C exports) pass untouched.

-- | One convention used by the checked same-module binding.
localCcallConv :: String
localCcallConv = "ghcjvm-local-ccall"

data ForeignRowKind = ImportRow | ExportRow deriving (Eq, Show)

-- | A typed foreign row for the current capture, keyed by
-- @(unit, module name)@ of the exact declaring module.
data ForeignRow = ForeignRow
  { frModuleKey :: (String, String)
  , frKind :: ForeignRowKind
  , frLabel :: String
  , frNormTy :: Type
  , frEligible :: Bool
  , frStableId :: Maybe Id
  }

moduleKeyOf :: Module -> (String, String)
moduleKeyOf m = (unitString (moduleUnit m), moduleNameString (moduleName m))

-- | Record the normalised signature type of one checked foreign
-- binder. See Note [Same-module checked local ccall export binding].
normalisedBinderTy :: Id -> TcM Type
normalisedBinderTy binder = do
  (Reduction _ normTy, _) <- normaliseFfiType (idType binder)
  pure normTy

collectForeignImportRow :: IORef [ForeignRow] -> LForeignDecl GhcTc -> TcM ()
collectForeignImportRow rows decl = case unLoc decl of
  ForeignImport {fd_name = binder, fd_fi = spec}
    | Just (lbl, eligible) <- importLabel spec ->
        setSrcSpanA (getLoc decl) $ do
          normTy <- normalisedBinderTy (unLoc binder)
          key <- moduleKeyOf <$> getModule
          liftIO (record rows ForeignRow
            { frModuleKey = key
            , frKind = ImportRow
            , frLabel = lbl
            , frNormTy = normTy
            , frEligible = eligible
            , frStableId = Nothing
            })
  _ -> pure ()

-- | The C label and same-module eligibility of an import spec:
-- eligible only for a static function @ccall safe@ import. A
-- @CLabel@ import of the same label is recorded ineligible so a
-- same-module export of that label fails closed instead of
-- silently binding to the label address.
importLabel :: ForeignImport GhcTc -> Maybe (String, Bool)
importLabel (CImport _ conv safety _ spec) = case spec of
  CFunction (StaticTarget _ lbl _ isFun) ->
    Just (unpackFS lbl, unLoc conv == CCallConv && unLoc safety == PlaySafe && isFun)
  CFunction DynamicTarget -> Nothing
  CLabel lbl -> Just (unpackFS lbl, False)
  CWrapper -> Nothing

collectForeignExportRow :: IORef [ForeignRow] -> LForeignDecl GhcTc -> TcM ()
collectForeignExportRow rows decl = case unLoc decl of
  ForeignExport {fd_name = binder, fd_fe = CExport _ spec}
    | CExportStatic _ lbl conv <- unLoc spec ->
        setSrcSpanA (getLoc decl) $ do
          let stableId = unLoc binder
          normTy <- normalisedBinderTy stableId
          key <- moduleKeyOf <$> getModule
          liftIO (record rows ForeignRow
            { frModuleKey = key
            , frKind = ExportRow
            , frLabel = unpackFS lbl
            , frNormTy = normTy
            , frEligible = conv == CCallConv
            , frStableId = Just stableId
            })
  _ -> pure ()

-- Note [Checked BMSTG cache beside the real .hi]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The production one-shot lanes ('AutoWithGraph', the bare
-- @--make@ testsuite lane, and 'NoLinkWithGraph' for
-- @--make -c@) run as separate processes per testsuite command:
-- preliminary @-c@ steps, then a final @--make@.  Stock @ghc@
-- reuses the preliminary @.hi@ files in the final step (GHC's
-- own @checkOldIface@ decides freshness from the hashes recorded
-- in the @.hi@, and prints no @Compiling@ line for reused
-- modules).  This cache is enabled ONLY by the explicit private
-- testsuite-adapter env (see 'resolveBmstgCache') on those
-- supported lanes with no custom output dirs; ambient or
-- malformed values neutralize to the ordinary scratch +
-- forced-recompilation capture, so production compiles never
-- silently enable it.  When enabled, @.hi@, object and BMSTG
-- artifacts live in a stable private per-test namespace derived
-- from the canonical cwd, the adapter epoch (validated compiler
-- SHA-256 + loaded boot index SHA-256 + real RTS classes) and
-- the semantic flags -- never beside the user sources, never
-- clobbering them.  Dependency edits therefore land in the same
-- namespace, where GHC's own check recompiles what changed and
-- the hook recaptures it (fresh results, never a permanent
-- refusal); an epoch or flag change lands in a fresh namespace
-- and recaptures everything.
--
-- Each captured module writes, beside its real private @.hi@, a
-- sealed BMSTG (@<hi>.bmstg@: the checked canonical
-- 'freezeBinary' bytes under a text seal) and the same checked
-- payload bytes as its real object at @ml_obj_file@ (the actual
-- per-module emitted binary GHC's recompilation bookkeeping
-- timestamps -- never a faked or merely touched file, and no
-- assembler runs).  After a successful load, modules GHC found
-- up to date (so the STG hook never fired) are filled from cache
-- only when the recomputed seal matches exactly: unit, module,
-- source SHA-256, own @.hi@ SHA-256, optimisation flag, every
-- semantic flag in order (package operands included, duplicates
-- kept), and the adapter epoch; the stored payload SHA-256 must
-- equal the payload bytes and the object file's SHA-256.  All
-- hashes are full SHA-256 via 'PkgCasHash' ('sha256' +
-- 'toHexLower'), never the 128-bit GHC 'Fingerprint'.  Trust
-- toggles (@-trust@/@-distrust@/@-fpackage-trust@ and friends,
-- pair operands included) are excluded from the seal and the
-- namespace: Safe Haskell trust is rechecked by GHC itself
-- against the persisted real @.hi@ whenever an importer is
-- (re)compiled, and ''multi_compile'' steps legitimately differ
-- in them.  Own-@.hi@ binding makes that sound: the @.hi@ whose
-- trust requirements GHC reads is byte-identical to the one the
-- BMSTG was captured against.  Transitive dependency hashes are
-- deliberately NOT re-derived in the seal: freshness of
-- dependencies is GHC's entity-level verdict this run (a module
-- is filled only if GHC recompiled neither it nor, transitively,
-- anything it depends on -- the hook would have fired), so
-- body-only dependency edits that GHC tolerates keep a correct
-- BMSTG instead of seal-refusing forever.  Any missing, corrupt
-- or mismatched cache/object refuses fail-closed through the
-- ordinary module-failure path; writes go to a private unique
-- temp directory and rename into place.  All other capture
-- lanes keep the scratch redirect and forced recompilation
-- unchanged.

-- | A staging override for one capture on the deferred lane:
-- (expected canonical final namespace, caller-owned private
-- staging directory).  The staging directory must be a brand-new
-- @mkdtemp@ child of the adapter-owned root; the final namespace
-- is never created or written by the capture.
type BmstgStagingOverride = (FilePath, FilePath)

-- | Validated private cache configuration for one capture.
data BmstgCacheCfg = BmstgCacheCfg
  { bcDir :: FilePath
  , bcHiDir :: FilePath
  , bcObjDir :: FilePath
  , bcEpoch :: String
  , bcRoot :: FilePath
  }

-- | The seal of one cached module.  Compared with derived 'Eq'
-- at fill time (payload field verified against the actual bytes
-- separately); see Note [Checked BMSTG cache beside the real .hi].
data BmstgSeal = BmstgSeal
  { bsModule :: String
  , bsUnit :: String
  , bsSourceSha :: String
  , bsHiSha :: String
  , bsPayloadSha :: String
  , bsOpt :: String
  , bsEpoch :: String
  , bsFlags :: [String]
  } deriving (Eq, Show)

-- | Safe Haskell trust toggles, excluded from seal/namespace.
isTrustFlag :: String -> Bool
isTrustFlag f
  | f `elem` ["-trust", "-distrust", "-fpackage-trust", "-distrust-all-packages"] = True
  | take 7 f == "-trust=" || take 10 f == "-distrust=" = True
  | otherwise = False

-- | A user-supplied custom output-dir token: the cache lanes
-- support no custom dirs (driver cfg already excludes @-odir@ on
-- the no-link lane; this also catches forwarded flag spellings).
isCustomDirToken :: String -> Bool
isCustomDirToken f
  | f `elem` ["-o", "-odir", "-hidir", "-outputdir", "--out-dir"] = True
  | any (`isPrefixOf` f) ["-odir=", "-hidir=", "-outputdir=", "--out-dir="] = True
  | take 5 f == "-odir" && length f > 5 = True
  | take 6 f == "-hidir" && length f > 6 = True
  | take 10 f == "-outputdir" && length f > 10 = True
  | otherwise = False

-- | Jobs plumbing token (@-j4@), not a semantic flag.
isJobsFlag :: String -> Bool
isJobsFlag f = take 2 f == "-j"
  && not (null (drop 2 f)) && all (`elem` "0123456789") (drop 2 f)

-- | Every semantic flag of one capture, in order with duplicates
-- (package operand/order changes included), minus trust toggles
-- (pair operands consumed with them) and the jobs token.  The
-- driver adds only plumbing (@-j@) around these; everything else
-- the driver forwarded is bound.
semanticCacheFlags :: [String] -> [String]
semanticCacheFlags = go
  where
    go [] = []
    go ("-trust" : _ : rest) = go rest
    go ("-distrust" : _ : rest) = go rest
    go (f : rest)
      | isTrustFlag f = go rest
      -- -c is quiet and bare --make is verbose. This affects GHC's
      -- messager only, not the generated code or the dependency graph.
      | f `elem` ["-v", "-v0", "-v1", "-v2", "-v3", "-v4", "-v5"] = go rest
      | isJobsFlag f = go rest
      | otherwise = f : go rest

-- | True iff exactly 64 lowercase hex digits, not all zero.
isHex64 :: String -> Bool
isHex64 s = length s == 64
  && all (`elem` "0123456789abcdef") s && any (/= '0') s

-- | Component-wise subtree test on canonical absolute paths.
isSubPathOf :: FilePath -> FilePath -> Bool
isSubPathOf parent child = (parent ++ "/") `isPrefixOf` child

joinNul :: [String] -> String
joinNul = intercalate "\0"

-- | Resolve the private cache for this capture, or 'Nothing'
-- (cache disabled, ordinary scratch capture) when the lane is
-- unsupported or the adapter env is absent/malformed/ambient.
-- The namespace is a full SHA-256 of canonical cwd, epoch,
-- compiler version, libdir, optimisation, semantic flags and
-- include dirs, so any semantic change recaptures in a fresh
-- private directory instead of refusing against a stale seal.
resolveBmstgCache :: FilePath -> String -> [String] -> [FilePath] -> Bool
                  -> IO (Maybe BmstgCacheCfg)
resolveBmstgCache = bmstgResolve True

-- | Shared namespace resolution. With @createRoot@ the root and the
-- @hi@\/@obj@ directories are created exactly as the capture lane
-- always has; without it nothing is created and a missing root
-- simply resolves to 'Nothing' (the deferred-validation predicate
-- below must be side-effect free).
bmstgResolve :: Bool -> FilePath -> String -> [String] -> [FilePath] -> Bool
             -> IO (Maybe BmstgCacheCfg)
bmstgResolve createRoot libdir optArg flags includes eligible
  | not eligible = pure Nothing
  | otherwise = do
      mEnable <- lookupEnv "GHCJVM_TESTSUITE_BMSTG_ENABLE"
      mRoot <- lookupEnv "GHCJVM_TESTSUITE_BMSTG_ROOT"
      mEpoch <- lookupEnv "GHCJVM_TESTSUITE_BMSTG_EPOCH"
      case (mEnable, mRoot, mEpoch) of
        (Just "1", Just rootRaw, Just epoch)
          | isHex64 epoch, isAbsolutePath rootRaw -> do
              r <- try (do when createRoot (createDirectoryIfMissing True rootRaw)
                           rootCanon <- canonicalizePath rootRaw
                           cwdCanon <- canonicalizePath =<< getCurrentDirectory
                           pure (rootCanon, cwdCanon))
                   :: IO (Either SomeException (FilePath, FilePath))
              case either (const Nothing) (build epoch) r of
                Nothing -> pure Nothing
                Just cfg
                  | not createRoot -> pure (Just cfg)
                  | otherwise -> do
                      r2 <- try (createDirectoryIfMissing True (bcHiDir cfg)
                                 >> createDirectoryIfMissing True (bcObjDir cfg))
                            :: IO (Either SomeException ())
                      pure (either (const Nothing) (const (Just cfg)) r2)
        _ -> pure Nothing
  where
    isAbsolutePath p = "/" `isPrefixOf` p
      && all (`notElem` "\n\r\0") p
    build epoch (rootCanon, cwdCanon)
      | rootCanon == "/" || rootCanon == cwdCanon = Nothing
      | isSubPathOf rootCanon cwdCanon = Nothing
      | isSubPathOf cwdCanon rootCanon = Nothing
      | otherwise =
          let ns = toHexLower (sha256 (stringToUtf8 (joinNul
                  [ cwdCanon, epoch, cProjectVersion, libdir, optArg
                  , joinNul (semanticCacheFlags flags)
                  , joinNul includes ])))
              dir = rootCanon </> ns
              cfg = BmstgCacheCfg { bcDir = dir
                                  , bcHiDir = dir </> "hi"
                                  , bcObjDir = dir </> "obj"
                                  , bcEpoch = epoch
                                  , bcRoot = rootCanon }
          in Just cfg

-- Note [Deferred boot-index validation on the fresh private lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The testsuite adapter's private BMSTG lane (validated env
-- triple, adapter-owned @0700@ root, no custom output dirs) may
-- run the pinned capture BEFORE the expensive boot-index
-- validation on exactly one narrow shape: a compile-only
-- single-source no-explicit-output command whose namespace is
-- still absent (a 'getSymbolicLinkStatus' does-not-exist answer;
-- any other status or error keeps the archive-first order). A
-- frontend rejection (the T8431 parse-error shape) then surfaces
-- in milliseconds instead of after the full archive validation,
-- with the identical diagnostic and no duplicated message. This
-- predicate is the guard, and it is deliberately stricter than
-- the capture lane's own shape check: presence of the env triple
-- alone never suffices. The namespace must resolve through the
-- same computation the capture will use (same libdir, opt,
-- semantic flags and includes), the root must be the adapter's
-- own directory (owned by the effective user, no group/other
-- permission bits -- the invariant the adapter stamps when it
-- creates the root), no custom-dir token may be present, and
-- the namespace must not exist yet. Any existing namespace --
-- populated or merely an empty directory a concurrent writer
-- created -- keeps the archive-first order, so reusable-cache
-- runs (Check04/Roles12/ImpSafe03 shapes) are untouched. On the
-- deferred lane the capture writes only into a brand-new private
-- staging directory (a @mkdtemp@ child of the owned root) via
-- 'captureWithStaging'; the driver brackets that staging
-- directory across capture and boot-index validation, removes
-- only the staging directory on any failure, and publishes it by
-- rename into the still-absent final namespace only after the
-- boot index validates. No non-staging directory is ever
-- deleted, and a namespace a concurrent writer populated in the
-- meantime is never removed or overwritten.
bmstgAbsentNamespace :: FilePath -> String -> [String] -> [FilePath] -> Bool
                     -> IO (Maybe (FilePath, FilePath))
bmstgAbsentNamespace libdir optArg flags includes eligible
  | not eligible = pure Nothing
  | any isCustomDirToken flags = pure Nothing
  | otherwise = do
      mCfg <- bmstgResolve False libdir optArg flags includes True
      case mCfg of
        Nothing -> pure Nothing
        Just cfg -> do
          owned <- bmstgRootOwned cfg
          absent <- namespaceAbsent (bcDir cfg)
          pure (if owned && absent
                then Just (bcDir cfg, bcRoot cfg) else Nothing)

-- | True iff the path does not exist at all: a symbolic-link
-- status reporting does-not-exist. A present path of any kind
-- (file, directory or link), and every other error, is not
-- absent, so its caller keeps the ordinary archive-first order
-- (and never deletes it).
namespaceAbsent :: FilePath -> IO Bool
namespaceAbsent dir = do
  r <- try (getSymbolicLinkStatus dir) :: IO (Either IOException FileStatus)
  pure (either isDoesNotExistError (const False) r)

-- | Cache resolution with an optional staging override. Without
-- one this is exactly 'resolveBmstgCache'. With one, the final
-- namespace is resolved without creating anything: when the
-- computed canonical namespace does not exactly match the
-- override's expected final directory (or the staging directory
-- is not a direct child of the computed owned root), resolution
-- fails closed and nothing is created anywhere. Only on an exact
-- match are the staging @hi@/@obj@ directories created, and
-- the returned configuration addresses the staging directory,
-- never the final namespace.
resolveBmstgCacheStaged :: Maybe BmstgStagingOverride
                        -> FilePath -> String -> [String] -> [FilePath] -> Bool
                        -> IO (Either String (Maybe BmstgCacheCfg))
resolveBmstgCacheStaged Nothing libdir optArg flags includes eligible =
  Right <$> resolveBmstgCache libdir optArg flags includes eligible
resolveBmstgCacheStaged (Just (expected, staging)) libdir optArg flags includes eligible
  | not eligible =
      pure (Left "bmstg-cache: staging override supplied for an ineligible capture lane (refusing)")
  | any isCustomDirToken flags =
      pure (Left "bmstg-cache: staging override with a custom output directory (refusing)")
  | otherwise = do
      mCfg <- bmstgResolve False libdir optArg flags includes True
      case mCfg of
        Nothing ->
          pure (Left ("bmstg-cache: staging override mismatch: no private BMSTG namespace resolves for expected "
                      ++ expected ++ " (refusing)"))
        Just cfg
          | bcDir cfg /= expected ->
              pure (Left ("bmstg-cache: staging override mismatch: computed namespace "
                          ++ bcDir cfg ++ " /= expected " ++ expected ++ " (refusing)"))
          | otherwise -> do
              r <- try (canonicalizePath staging) :: IO (Either SomeException FilePath)
              case r of
                Left e ->
                  pure (Left ("bmstg-cache: staging override: cannot canonicalise staging directory "
                              ++ staging ++ ": " ++ show e ++ " (refusing)"))
                Right canonStaging
                  | takeDirectory canonStaging /= bcRoot cfg || canonStaging == expected ->
                      pure (Left ("bmstg-cache: staging override: staging directory "
                                  ++ canonStaging ++ " is not a private staging child of "
                                  ++ bcRoot cfg ++ " (refusing)"))
                  | otherwise -> do
                      let staged = cfg { bcDir = canonStaging
                                       , bcHiDir = canonStaging </> "hi"
                                       , bcObjDir = canonStaging </> "obj" }
                      r2 <- try (createDirectoryIfMissing True (bcHiDir staged)
                                 >> createDirectoryIfMissing True (bcObjDir staged))
                            :: IO (Either SomeException ())
                      pure (either
                        (\e -> Left ("bmstg-cache: staging override: cannot create staging directories under "
                                     ++ canonStaging ++ ": " ++ show e ++ " (refusing)"))
                        (const (Right (Just staged))) r2)

-- | The adapter-owned root invariant: an existing directory owned
-- by the effective user with no group/other permission bits.
bmstgRootOwned :: BmstgCacheCfg -> IO Bool
bmstgRootOwned cfg = do
  euid <- getEffectiveUserID
  r <- try (getFileStatus (bcRoot cfg)) :: IO (Either SomeException FileStatus)
  pure (either (const False) (check euid) r)
  where
    check owner st = isDirectory st && fileOwner st == owner
      && (fileMode st `intersectFileModes` groupOtherModes) == nullFileMode
    groupOtherModes = foldl unionFileModes nullFileMode
      [ groupReadMode, groupWriteMode, groupExecuteMode
      , otherReadMode, otherWriteMode, otherExecuteMode ]

-- | The cache file beside one module's private @.hi@.
cachePathOf :: ModSummary -> FilePath
cachePathOf ms = ml_hi_file (ms_location ms) ++ ".bmstg"

bindEitherIO :: IO (Either String a) -> (a -> IO (Either String b)) -> IO (Either String b)
bindEitherIO m f = m >>= either (pure . Left) f

-- | Full SHA-256 (hex) of one file's bytes, fail-closed.
readSha :: FilePath -> IO (Either String String)
readSha path = do
  r <- try (BS.readFile path) :: IO (Either SomeException BS.ByteString)
  pure (either
    (\e -> Left ("bmstg-cache: cannot read " ++ path ++ ": " ++ show e))
    (Right . toHexLower . sha256) r)

-- | Validate that an artifact path stays in the private namespace.
validateUnderCache :: BmstgCacheCfg -> FilePath -> IO (Either String ())
validateUnderCache cfg path
  | isSubPathOf (bcDir cfg) path = pure (Right ())
  | otherwise = pure (Left ("bmstg-cache: artifact escapes private cache: " ++ path))

-- | The current seal of one graph module (payload hash filled at
-- write time), recomputed from live source, own @.hi@ and flags.
currentBmstgSeal :: BmstgCacheCfg -> String -> [String] -> ModSummary
                 -> IO (Either String BmstgSeal)
currentBmstgSeal cfg optArg flags ms =
  case ml_hs_file (ms_location ms) of
    Nothing -> pure (Left ("bmstg-cache: module " ++ name ++ " has no source file"))
    Just srcPath ->
      bindEitherIO (readSha srcPath) $ \srcSha ->
      bindEitherIO (readSha (ml_hi_file (ms_location ms))) $ \hiSha ->
      pure (Right BmstgSeal
        { bsModule = name
        , bsUnit = unitString (moduleUnit (ms_mod ms))
        , bsSourceSha = srcSha
        , bsHiSha = hiSha
        , bsPayloadSha = ""
        , bsOpt = optArg
        , bsEpoch = bcEpoch cfg
        , bsFlags = semanticCacheFlags flags
        })
  where
    name = moduleNameString (ms_mod_name ms)

-- | Write bytes via a private unique temp dir + rename.
writeCacheFile :: FilePath -> BS.ByteString -> IO (Either String ())
writeCacheFile path bytes = do
  createDirectoryIfMissing True (takeDirectory path)
  bracket (mkdtemp (takeDirectory path </> ".bmstg-tmp-")) removePathForcibly $ \tdir -> do
    let tmp = tdir </> "entry"
    r <- try (BS.writeFile tmp bytes >> renameFile tmp path)
         :: IO (Either SomeException ())
    pure (either
      (\e -> Left ("bmstg-cache: cannot write " ++ path ++ ": " ++ show e))
      (const (Right ())) r)

-- | Persist one captured module: real checked payload object at
-- @ml_obj_file@ first, then the sealed BMSTG as commit point.
writeBmstgCache :: BmstgCacheCfg -> FilePath -> FilePath -> BmstgSeal -> MstgModule
                -> IO (Either String ())
writeBmstgCache cfg cachePath objPath seal mm =
  bindEitherIO (validateUnderCache cfg cachePath) $ \() ->
  bindEitherIO (validateUnderCache cfg objPath) $ \() ->
  bindEitherIO (writeCacheFile objPath payload) $ \() ->
  writeCacheFile cachePath bytes
  where
    payload = freezeBinary mm
    sealed = seal { bsPayloadSha = toHexLower (sha256 payload) }
    bytes = BS.append (stringToUtf8 (encodeBmstgSeal sealed)) payload

-- | Load and verify one cached module: path containment, seal
-- equality (sans payload field), payload SHA-256 binding to the
-- actual bytes, checked thaw, unit/module identity, and the
-- object file present with the same payload SHA-256.
loadBmstgCache :: BmstgCacheCfg -> BmstgSeal -> FilePath -> FilePath -> String
               -> IO (Either String MstgModule)
loadBmstgCache cfg current cachePath objPath name =
  bindEitherIO (validateUnderCache cfg cachePath) $ \() ->
  bindEitherIO (validateUnderCache cfg objPath) $ \() ->
  do have <- doesFileExist cachePath
     if not have
       then pure (Left ("bmstg-cache: missing checked BMSTG for " ++ name
                  ++ " at " ++ cachePath ++ " (refusing unverified .hi reuse)"))
       else do
         r <- try (BS.readFile cachePath) :: IO (Either SomeException BS.ByteString)
         case r of
           Left e -> pure (Left ("bmstg-cache: cannot read " ++ cachePath ++ ": " ++ show e))
           Right bytes -> case decodeBmstgCache bytes current name of
             Left e -> pure (Left e)
             Right (stored, mm) ->
               bindEitherIO (readSha objPath) $ \objSha ->
               if objSha == bsPayloadSha stored
                 then pure (Right mm)
                 else pure (Left ("bmstg-cache: missing or corrupt object for "
                            ++ name ++ " (refusing unverified .hi reuse)"))

-- | Split a cache file at the BMSTG magic, verify the seal and
-- payload hash exactly, then thaw with the checked decoder.
decodeBmstgCache :: BS.ByteString -> BmstgSeal -> String
                 -> Either String (BmstgSeal, MstgModule)
decodeBmstgCache bytes current name = case BS.breakSubstring binaryMagic bytes of
  (headBs, payload)
    | BS.null headBs || BS.null payload ->
        Left ("bmstg-cache: malformed cache for " ++ name)
    | otherwise -> do
        sealText <- utf8ToString headBs
        stored <- decodeBmstgSeal sealText
        if stored { bsPayloadSha = "" } /= current { bsPayloadSha = "" }
          then Left ("bmstg-cache: seal mismatch for " ++ name
               ++ " (source, .hi, flag or epoch changed; refusing)")
          else if not (isHex64 (bsPayloadSha stored))
                  || bsPayloadSha stored /= toHexLower (sha256 payload)
            then Left ("bmstg-cache: payload hash mismatch for " ++ name)
            else case thawBinary payload of
              Left err -> Left ("bmstg-cache: corrupt BMSTG for " ++ name ++ ": " ++ err)
              Right mm
                | mstgName mm /= name || mstgUnit mm /= bsUnit current ->
                    Left ("bmstg-cache: module mismatch for " ++ name)
                | otherwise -> Right (stored, mm)

-- | Encode a seal as unit-separator-joined text lines.
encodeBmstgSeal :: BmstgSeal -> String
encodeBmstgSeal bs = unlines
  [ "GHCJVM-BMSTG-CACHE 2"
  , "module=" ++ bsModule bs
  , "unit=" ++ bsUnit bs
  , "source=" ++ bsSourceSha bs
  , "hi=" ++ bsHiSha bs
  , "payload=" ++ bsPayloadSha bs
  , "opt=" ++ bsOpt bs
  , "epoch=" ++ bsEpoch bs
  , "flags=" ++ intercalate "\31" (bsFlags bs)
  , "end"
  ]

-- | Decode a seal strictly: exact header, exact field prefixes,
-- closing @end@ last, no extra lines.
decodeBmstgSeal :: String -> Either String BmstgSeal
decodeBmstgSeal sealText = case lines sealText of
  [hdr, mLine, uLine, sLine, hLine, pLine, oLine, eLine, fLine, "end"]
    | hdr == "GHCJVM-BMSTG-CACHE 2" -> do
        modName <- sealField "module=" mLine
        unit <- sealField "unit=" uLine
        srcSha <- sealField "source=" sLine
        hiSha <- sealField "hi=" hLine
        payloadSha <- sealField "payload=" pLine
        opt <- sealField "opt=" oLine
        epoch <- sealField "epoch=" eLine
        flgs <- sealField "flags=" fLine
        pure BmstgSeal
          { bsModule = modName
          , bsUnit = unit
          , bsSourceSha = srcSha
          , bsHiSha = hiSha
          , bsPayloadSha = payloadSha
          , bsOpt = opt
          , bsEpoch = epoch
          , bsFlags = if null flgs then [] else splitSep '\31' flgs
          }
  _ -> Left "bmstg-cache: malformed seal"
  where
    sealField prefix line = case stripPrefix prefix line of
      Just v -> Right v
      Nothing -> Left ("bmstg-cache: malformed seal field: " ++ line)

-- | Split on one separator character, keeping empty fields.
splitSep :: Char -> String -> [String]
splitSep c s = case break (== c) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitSep c rest

-- | One successful cache-lane load: persist every captured
-- module, fill every up-to-date module from its verified cache.
-- Failures ride the ordinary module-failure channel.
applyBmstgCache :: BmstgCacheCfg -> String -> [String] -> ModuleGraph
                -> [(String, MstgModule)]
                -> IO ([(String, MstgModule)], [(String, [String])])
applyBmstgCache cfg optArg flags graph held = do
  let summaries = [ms | ms <- mgModSummaries graph, ms_hsc_src ms == HsSrcFile]
      heldNames = map fst held
  writes <- mapM writeOne held
  fills <- mapM fillOne [ms | ms <- summaries
                            , moduleNameString (ms_mod_name ms) `notElem` heldNames]
  let writeFails = [(n, [e]) | (n, Left e) <- writes]
      fillFails = [(n, [e]) | (n, Left e) <- fills]
      additions = [p | (n, Right mm) <- fills, let p = (n, mm)]
  pure (held ++ additions, writeFails ++ fillFails)
  where
    summaryOf name = find (\ms -> moduleNameString (ms_mod_name ms) == name)
                     [m | m <- mgModSummaries graph, ms_hsc_src m == HsSrcFile]
    writeOne (name, mm) = case summaryOf name of
      Nothing -> pure (name, Left ("bmstg-cache: captured module not in graph: " ++ name))
      Just ms -> do
        r <- bindEitherIO (currentBmstgSeal cfg optArg flags ms)
               $ \seal -> writeBmstgCache cfg (cachePathOf ms)
                             (ml_obj_file (ms_location ms)) seal mm
        pure (name, r)
    fillOne ms = do
      let name = moduleNameString (ms_mod_name ms)
      r <- bindEitherIO (currentBmstgSeal cfg optArg flags ms)
             $ \seal -> loadBmstgCache cfg seal (cachePathOf ms)
                           (ml_obj_file (ms_location ms)) name
      pure (name, r)


-- | Interpret one 'G.runGhc' capture outcome fail-closed: load
-- failure, per-module lowering\/lint failures, duplicate captures and
-- graph modules never captured are all 'Left'; success returns the modules
-- sorted by module name.
finishCapture :: Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])], [String]) -> Either String [MstgModule]
finishCapture (Left ex) = Left ("capture: " ++ show ex)
finishCapture (Right (res, held, failed, required))
  | not (G.succeeded res) = Left ("capture: GHC load failed for " ++ unwords required)
  | not (null failed) =
      Left ("capture: module failures: "
        ++ intercalate "; " [n ++ ": " ++ intercalate "; " msgs | (n, msgs) <- failed]
       )
  | not (null dups) = Left ("capture: duplicate captured module: " ++ unwords dups)
  | not (null missing) =
      Left ("capture: no MSTG module captured for: " ++ unwords missing)
  | otherwise = Right (map snd sorted)
  where
    heldNameList = map fst held
    heldNames = Set.fromList heldNameList
    missing = filter (`Set.notMember` heldNames) required
    dups = [n | n : _ : _ <- group (sort heldNameList)]
    sorted = sortOn fst held

-- See Note [Capture driver sources].
record :: IORef [a] -> a -> IO ()
record ref val = atomicModifyIORef' ref (\xs -> (val : xs, ()))

-- | True exactly for @Ptr a@ (one argument, the wired-in @Ptr@
-- tycon by unique, never by printed name).
isPtrTy :: Type -> Bool
isPtrTy ty = case splitTyConApp_maybe ty of
  Just (tc, [_]) -> hasKey tc ptrTyConKey
  _ -> False

-- | True exactly for @Ptr a -> Ptr b -> IO ()@ over normalised
-- types. See Note [Same-module checked local ccall export binding].
validLocalCcallTy :: Type -> Bool
validLocalCcallTy ty =
  let (argTys, resTy) = splitFunTys (dropForAlls ty)
  in length argTys == 2
       && all isPtrTy (map scaledThing argTys)
       && case tcSplitIOType_maybe resTy of
            Just (_, payloadTy) -> eqType payloadTy unitTy
            Nothing -> False

-- | Top-level 'Id's of one STG top binding, in document order.
topBindingIds :: CgStgTopBinding -> [Id]
topBindingIds (StgTopStringLit binder _) = [binder]
topBindingIds (StgTopLifted (StgNonRec binder _)) = [binder]
topBindingIds (StgTopLifted (StgRec pairs)) = map fst pairs

-- | Namespace and field parent of an occurrence, mirroring the
-- assignment 'StgToMstg' performs for top-level binders.
-- 'Nothing' is an unknown namespace, refused fail-closed there too.
nsPairOf :: OccName -> Maybe (String, Maybe String)
nsPairOf occ = case fieldOcc_maybe occ of
  Just parent -> Just ("f", Just (unpackFS parent))
  Nothing
    | isDataConNameSpace sp -> Just ("d", Nothing)
    | isTcClsNameSpace sp -> Just ("t", Nothing)
    | isTvNameSpace sp -> Just ("tv", Nothing)
    | isVarNameSpace sp -> Just ("v", Nothing)
    | otherwise -> Nothing
  where
    sp = occNameSpace occ

-- | The name-derived MSTG identity of an external 'Id': exactly
-- the identity 'StgToMstg' assigns an external top-level binder
-- (declaring unit\/module, no ordinal). No ordinal system is
-- duplicated here; the stable export id from 'tcFExport' is
-- external, so this is its only possible top-level identity.
globalIdentOf :: Id -> Maybe MstgIdent
globalIdentOf i = case nameModule_maybe (idName i) of
  Nothing -> Nothing
  Just m -> case nsPairOf occ of
    Nothing -> Nothing
    Just (ns, parent) -> Just (MstgIdent (Just (unitString (moduleUnit m)))
      (Just (moduleNameString (moduleName m))) ns (occNameString occ) parent Nothing)
  where
    occ = nameOccName (idName i)

-- | Prove the symbol binding for one export row: the row's stable
-- 'Id' (from the checked @ForeignExport.fd_name@) must be
-- external, declared in this exact module (unit and name), its
-- name-derived identity must be the unique of exactly one exact
-- top-level STG binder of this module, and that identity must
-- occur exactly once as a top-level binder of the translated
-- module. Anything else refuses fail-closed.
-- See Note [Same-module checked local ccall export binding].
proofStableIdent :: Module -> [CgStgTopBinding] -> Id -> MstgModule -> Either String MstgIdent
proofStableIdent this binds stableId mm = case nameModule_maybe (idName stableId) of
  Nothing -> Left (msg "stable export id has no module")
  Just m
    | not (isExternalName (idName stableId)) ->
        Left (msg "stable export id is not an external name")
    | moduleKeyOf m /= moduleKeyOf this ->
        Left (msg "stable export id declared in another module")
    | otherwise -> case (matches, globalIdentOf stableId) of
        ([topId], Just ident)
          | getUnique topId == getUnique stableId
          , length (filter (== ident) topIdents) == 1 -> Right ident
        _ -> Left (msg "stable export id is not a unique exact top-level binder")
  where
    msg suffix = "capture: same-module ccall export in "
      ++ moduleNameString (moduleName this) ++ ": " ++ suffix
    tops = concatMap topBindingIds binds
    matches = filter (\i -> getUnique i == getUnique stableId) tops
    topIdents = concatMap itemBinders (mstgItems mm)
    itemBinders (MBindGroup _ bs) = [binderIdent b | MstgBind b _ <- bs]
    itemBinders (MStringItem b _) = [binderIdent b]

-- | Prove every same-module export\/import link of this module and
-- rewrite its MSTG sites. See Note [Same-module checked local
-- ccall export binding].
bindLocalCcallExports :: Module -> [CgStgTopBinding] -> [ForeignRow] -> MstgModule -> Either [String] MstgModule
bindLocalCcallExports this binds rows mm = case proveLinks of
    Left err -> Left [err]
    Right links -> case rewriteItems links exportLabels mm of
      Left err -> Left [err]
      Right mm' -> Right mm'
  where
    key = moduleKeyOf this
    modRows = filter (\r -> frModuleKey r == key) rows
    exportLabels = nub [frLabel r | r <- modRows, frKind r == ExportRow]
    proveLinks = foldl proveOne (Right []) exportLabels
    proveOne acc label = do
      links <- acc
      let imps = [r | r <- modRows, frKind r == ImportRow, frLabel r == label]
      case imps of
        [] -> Right links
        _ -> do
          ident <- proveLink label
          Right ((label, ident) : links)
    proveLink label = do
      let exps = [r | r <- modRows, frKind r == ExportRow, frLabel r == label]
          imps = [r | r <- modRows, frKind r == ImportRow, frLabel r == label]
      expRow <- exactlyOne label "export" exps
      impRow <- exactlyOne label "import" imps
      unless (eligible expRow) (Left (msg label "export is not a static ccall export"))
      unless (eligible impRow) (Left (msg label "import is not a ccall safe static function import"))
      unless (eqType (frNormTy impRow) (frNormTy expRow))
        (Left (msg label "import and export signatures differ"))
      unless (validLocalCcallTy (frNormTy expRow))
        (Left (msg label "signature is not Ptr a -> Ptr b -> IO ()"))
      stableId <- case frStableId expRow of
        Just sid -> Right sid
        Nothing -> Left (msg label "export row has no stable id")
      proofStableIdent this binds stableId mm
    eligible = frEligible
    exactlyOne label kind rs = case rs of
      [r] -> Right r
      _ -> Left (msg label ("expected exactly one " ++ kind ++ " row, found " ++ show (length rs)))
    msg label suffix = "capture: same-module ccall export " ++ label ++ " in "
      ++ moduleNameString (moduleName this) ++ ": " ++ suffix

-- | The original payload shape @[addr, addr, void]@: three var
-- args, fixed by the Tc proof above. Binder representations of
-- this well-formed payload are validated by lint after the
-- rewrite, so no duplicate representation walk is kept here.
validPayload :: [MstgArg] -> Bool
validPayload [MVarArg _, MVarArg _, MVarArg _] = True
validPayload _ = False

rewriteItems :: [(String, MstgIdent)] -> [String] -> MstgModule -> Either String MstgModule
rewriteItems links exportLabels mm = do
  items <- mapM rewriteItem (mstgItems mm)
  pure (mm {mstgItems = items})
  where
    rewriteItem item = case item of
      MStringItem _ _ -> Right item
      MBindGroup rec bs -> MBindGroup rec <$> mapM rewriteBind bs
    rewriteBind (MstgBind b rhs) = MstgBind b <$> rewriteRhs rhs
    rewriteRhs rhs = case rhs of
      MClosure upd ccs free args body ty dead ->
        (\body' -> MClosure upd ccs free args body' ty dead) <$> rewriteExpr body
      MConRhs _ _ _ _ -> Right rhs
      MThunk body -> MThunk <$> rewriteExpr body
      MSingleEntry body -> MSingleEntry <$> rewriteExpr body
      MSelector _ _ _ -> Right rhs
    rewriteAlt (MstgAlt con bs body) = (\body' -> MstgAlt con bs body') <$> rewriteExpr body
    rewriteExpr expr = case expr of
      MOp op@(MForeignStatic conv safety sym _) args reps tycon
        | sym `elem` exportLabels -> rewriteSite conv safety sym args reps tycon
        | otherwise -> Right (MOp op args reps tycon)
      MOp _ _ _ _ -> Right expr
      MCase scrut binder altTy alts -> do
        scrut' <- rewriteExpr scrut
        alts' <- mapM rewriteAlt alts
        pure (MCase scrut' binder altTy alts')
      MLet rec bs body -> do
        bs' <- mapM rewriteBind bs
        body' <- rewriteExpr body
        pure (MLet rec bs' body')
      MLetNoEscape rec bs body -> do
        bs' <- mapM rewriteBind bs
        body' <- rewriteExpr body
        pure (MLetNoEscape rec bs' body')
      MTick tick body -> MTick tick <$> rewriteExpr body
      MSpeculativeEval n a b -> do
        a' <- rewriteExpr a
        b' <- rewriteExpr b
        pure (MSpeculativeEval n a' b')
      MTmcLoop hole inp body cons elemFn tailFn ->
        (\body' -> MTmcLoop hole inp body' cons elemFn tailFn) <$> rewriteExpr body
      MSimdCountedLoop n idx bound body ->
        (\body' -> MSimdCountedLoop n idx bound body') <$> rewriteExpr body
      MChargeBytes n body -> MChargeBytes n <$> rewriteExpr body
      MApp _ _ -> Right expr
      MVar _ -> Right expr
      MLit _ -> Right expr
      MCon _ _ -> Right expr
      MDirectCall _ _ _ -> Right expr
      MPureRecCall _ _ _ _ -> Right expr
      MUnboxedReturn _ _ -> Right expr
      MAllocCon _ _ _ -> Right expr
      MAllocSelector _ _ _ -> Right expr
      MRegionVirtualCon _ _ -> Right expr
      MManagedSlice _ _ _ -> Right expr
      MMakeHaskellWeak _ _ _ -> Right expr
    rewriteSite conv safety sym args reps tycon = case lookup sym links of
      Nothing -> Left (siteMsg sym "exported label has no proven same-module import link")
      Just stable
        | conv /= "ccall" || safety /= "safe" ->
            Left (siteMsg sym "site is not a ccall safe foreign-static call")
        | not (null reps) || tycon /= Nothing ->
            Left (siteMsg sym "site physical result is not empty")
        | not (validPayload args) ->
            Left (siteMsg sym "site payload is not [addr, addr, void]")
        | otherwise -> Right (MOp (MForeignStatic localCcallConv "safe" sym True)
            (MVarArg stable : args) reps tycon)
    siteMsg sym suffix = "capture: same-module ccall export " ++ sym ++ ": " ++ suffix

installCaptureHook :: String -> [String] -> IORef [ForeignRow] -> IORef [(String, MstgModule)] -> IORef [(String, [String])] -> G.Ghc ()
installCaptureHook optArg opts foreignRows pending failures =
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just (hook e)}})
  where
    hook hookEnv cfg ipm tycons ccs binds = do
      let this = stgToCmmThisModule cfg
          plainName = moduleNameString (moduleName this)
          -- See Note [MHU frozen unit groups in capture]: with
          -- more than one home unit the pending key is
          -- unit-qualified (same module names in different units
          -- are different modules); single-unit keys are
          -- unchanged plain names.
          name = if Set.size (hsc_all_home_unit_ids hookEnv) > 1
                   then unitString (moduleUnit this) ++ ":" ++ plainName
                   else plainName
          sinput = StgInput
            { siModule = this
            , siOpt = optArg
            , siOptFlags = opts
            , siGhcVersion = cProjectVersion
            , siFrontendVersion = "unified-intree-wo"
            , siTyCons = tycons
            , siBinds = binds
            }
      liftIO $ do
        rows <- readIORef foreignRows
        case exportMstgModule jvm25Profile sinput of
          Left msgs -> record failures (name, msgs)
          -- See Note [Same-module checked local ccall export binding]:
          -- prove and rewrite after STG translation, before lint.
          Right mm -> case bindLocalCcallExports this binds rows mm of
            Left msgs -> record failures (name, msgs)
            Right bound ->
              -- Direct STG export uses the same per-binding ordinal supply
              -- as JSTG. See Note [Shadowed Local Ordinals (w297-g01)].
              case enforceLintBoundary "capture" True (renameShadowedLocals bound) of
                Left errs -> record failures (name, map lintText errs)
                Right checked -> record pending (name, checked)
      -- See Note [Cmm dumps during JVM capture].
      let logger = hsc_logger hookEnv
      when (logHasDumpFlag logger Opt_D_dump_cmm_from_stg) $ do
        let groups = StgToCmm.codeGen logger (hsc_tmpfs hookEnv) cfg ipm tycons ccs binds
            dumpGroup group = unless (null group) $
              putDumpFileMaybe logger Opt_D_dump_cmm_from_stg
                "Cmm produced by codegen" FormatCMM (pdoc (stgToCmmPlatform cfg) group)
        _ <- Stream.consume groups Stream.liftEff (liftIO . dumpGroup)
        pure ()
      pure (if stgToCmmOmitIfPragmas cfg then mkNameEnv [] else stgLFInfos (stgToCmmPlatform cfg) binds)

-- Note [Cmm dumps during JVM capture]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC.Driver.Main.doCodeGen normally prints each group emitted by the
-- STG hook. Our hook emits no groups since the JVM backend consumes STG
-- directly. For an explicit dump, run GHC's code generator on the same
-- inputs and print its groups as they arrive. Consume the stream with
-- the enclosing deterministic unique supply. Do not feed these diagnostic
-- groups to the native pipeline or change the LF infos used for capture.

-- | Include boot sources even though they contribute no archive member.
graphSourcePaths :: ModuleGraph -> [FilePath]
graphSourcePaths graph =
  [ path
  | ms <- mgModSummaries graph
  , Just path <- [ml_hs_file (ms_location ms)]
  ]

-- | HsSrcFile rows of one depanal graph. See Note [No-link graph report].
sourceGraphReport :: Bool -> ModuleGraph -> [(FilePath, String, [String])]
sourceGraphReport explicitUnits graph =
  [ (path, name, name : filter (/= name) (hsSrcNames below))
  | ms <- mgModSummaries graph
  , ms_hsc_src ms == HsSrcFile
  , Just path <- [ml_hs_file (ms_location ms)]
  , let name = qualifiedGraphName (ms_mod ms)
        below = mgReachableLoop graph [NodeKey_Module (msKey ms)]
  ]
  where
    -- See Note [MHU frozen unit groups in capture]: with modules
    -- from more than one home unit, row names and closure deps
    -- are unit-qualified (``unit:name``; unit ids contain no
    -- colon) so the driver can keep same-named modules apart.
    -- Explicit -unit invocation always publishes unit-qualified roots,
    -- including when downsweep finds sources in just one unit. Only
    -- implicit single-unit graphs use plain module names.
    graphUnitIds = nub
      [ unitString (moduleUnit (ms_mod ms0))
      | ms0 <- mgModSummaries graph
      , ms_hsc_src ms0 == HsSrcFile ]
    qualifiedGraphName md
      | explicitUnits || length graphUnitIds > 1 =
          unitString (moduleUnit md) ++ ":"
          ++ moduleNameString (moduleName md)
      | otherwise = moduleNameString (moduleName md)
    hsSrcNames nodes =
      [ qualifiedGraphName (moduleNodeInfoModule info)
      | ModuleNode _ info <- nodes
      , moduleNodeInfoHscSource info == Just HsSrcFile
      ]

-- Note [One-shot compile for explicit .hs-boot roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Stock bare @-c@ compiles an explicit @.hs-boot@ file one-shot and
-- writes a genuine @.hi-boot@; stock @--make -c@ ignores an isolated
-- boot target entirely (no @.hi-boot@, even under @-hidir@): depanal
-- summarises the exact file (@HsBootFile@) but the upsweep build plan
-- only compiles boot nodes that close a cycle. The capture load above
-- is that @--make@ machinery, so on the bare @-c@ lane an explicit boot
-- root can reach publication with a missing scratch interface. Only
-- there, recompile the missing explicit roots one-shot through the
-- same session ('compileOne\'', the compilation manager's
-- single-module compile) before 'bootInterfaceRows' reads them.
-- The root list is empty on the explicit @--make@ lane, so nothing is
-- compiled there and the driver publishes nothing for an isolated
-- root, exactly as stock. Transitive boot summaries are never
-- compiled here: a summary qualifies only when its canonical source
-- path is an explicit root. Safety: summaries come from the
-- already-guarded depanal graph; session object/interface/stub/tmp
-- dirs are the private scratch bracket and assemblers stay stubbed
-- by 'installNoAsmPhaseHook' (no native code generation, no link);
-- the STG capture hook is cleared in the one-shot env so a boot
-- module never enters the MSTG pending set (boot files contribute
-- no archive member). A summary the load already compiled (cycle)
-- has a non-empty scratch interface and is skipped; a root absent
-- from the graph gets no compile and still refuses at publication,
-- fail closed. Only a does-not-exist read counts as missing; every
-- other IO error and every compile failure propagates, never a
-- caught-and-hidden outcome. Retention stays the driver's
-- @keepPublicHi@ decision; see GhcdMain Note [boot43 one-shot
-- .hs-boot dispatch].
compileMissingBootRoots :: [FilePath] -> ModuleGraph -> G.Ghc ()
compileMissingBootRoots bareBootRoots graph = do
  rootIds <- liftIO (mapM canonicalizePath bareBootRoots)
  env <- getSession
  let quietEnv = env { hsc_hooks = (hsc_hooks env) { stgToCmmHook = Nothing } }
  boots <- liftIO $ filterM (isMissingExplicitRoot rootIds) (mgModSummaries graph)
  let total = length boots
  flip mapM_ (zip [(1 :: Int) ..] boots) $ \(idx, ms) -> do
    _hmi <- liftIO (compileOne' Nothing quietEnv ms idx total Nothing
                      emptyHomeModInfoLinkable)
    pure ()
  where
    isMissingExplicitRoot rootIds ms
      | null rootIds = pure False
      | ms_hsc_src ms /= HsBootFile = pure False
      | otherwise = case ml_hs_file (ms_location ms) of
          Nothing -> pure False
          Just path -> do
            canon <- canonicalizePath path
            if canon `elem` rootIds
              then BS.null <$> readBootInterface ms
              else pure False

-- Note [One-shot diagnostics before ghcExit]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Core Lint calls ghcExit after reporting an error. Stock one-shot GHC
-- lets that exit reach the top level. Here it would instead become a
-- second diagnostic from finishCapture. Track only errors delivered by
-- this compileOne' call, without examining rendered text. The marker
-- lets the caller run its failure action outside the capture exception
-- handler. Unreported exits retain the ordinary refusal path. Make.load'
-- has its own reporting semantics and never uses this wrapper.
data ReportedOneShotFailure = ReportedOneShotFailure
  deriving (Show)

instance Exception ReportedOneShotFailure

compileOneShotRoot :: G.HscEnv -> ModSummary -> Int -> IO ()
compileOneShotRoot env ms idx = do
  reported <- newIORef False
  let observe previous opts cls span' doc = do
        previous opts cls span' doc
        case cls of
          MCDiagnostic SevError _ _ -> writeIORef reported True
          _ -> pure ()
      loggedEnv = env { hsc_logger = pushLogHook observe (hsc_logger env) }
  -- See Note [Plain one-shot and stage-persistence levels].
  mg <- downsweepThunk loggedEnv ms
  let localEnv = setModuleGraph mg loggedEnv
  result <- try (compileOne' Nothing localEnv ms idx 1 Nothing
                   emptyHomeModInfoLinkable)
  case result of
    Right _ -> pure ()
    Left code -> do
      seenError <- readIORef reported
      if seenError && code == ExitFailure 1
        then throwIO ReportedOneShotFailure
        else throwIO code

-- Note [Local field diagnostics in a resident compiler]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The field namespace carries a FastString unique for the constructor.
-- An earlier compilation may have interned these strings in a different
-- order. OccEnv enumeration then changes the order of alternatives inside
-- one diagnostic. Sorting the message envelopes cannot fix that.
--
-- Order only local record-field candidates from a single source file, at
-- the point where a failed one-shot compilation hands its SourceError to
-- GHC's renderer. Preserve the selected child, spans, context, import
-- order and every other diagnostic. Name lookup is already complete.
--
-- For an ambiguous update, GHC uses the first parent to decide whether
-- to print "datatypes" or "pattern synonyms". Only reorder data parents
-- declared in the file containing the update. Keep the user's field list
-- intact, even when its order differs from the declarations.
orderFieldDiagnostics :: SourceError -> SourceError
orderFieldDiagnostics (SourceError messages) =
  SourceError (mkMessages (fmap orderEnvelope (getMessages messages)))
  where
    orderEnvelope msg = fmap (order (errMsgSpan msg)) msg
    order loc (GhcTcRnMessage diagnostic) = GhcTcRnMessage (fields loc diagnostic)
    order _ other = other

    fields loc (TcRnMessageWithInfo units (TcRnMessageDetailed info diagnostic)) =
      TcRnMessageWithInfo units (TcRnMessageDetailed info (fields loc diagnostic))
    fields loc (TcRnWithHsDocContext context diagnostic) =
      TcRnWithHsDocContext context (fields loc diagnostic)
    fields loc (TcRnBadRecordUpdate labels (MultiplePossibleParents (p, q, ps)))
      | let parents = p : q : ps
      , all isDataParent parents
      , let first = recSelParentName p
      , sameFile first (map recSelParentName (q : ps))
      , srcSpanFileName_maybe loc == srcSpanFileName_maybe (nameSrcSpan first)
      , a : b : rest <- sortBy byParent parents =
          TcRnBadRecordUpdate labels (MultiplePossibleParents (a, b, rest))
    fields _ (TcRnExportedParentChildMismatch parent thing child parents)
      | isFieldName child
      , sameFile parent (child : parents) =
          TcRnExportedParentChildMismatch parent thing child
            (sortBy bySource parents)
    fields _ (TcRnAmbiguousName env rdr matches)
      | all (\gre -> isLocalGRE gre && isRecFldGRE gre) matches
      , first NE.:| rest <- fmap greName matches
      , sameFile first rest =
          TcRnAmbiguousName env rdr (NE.sortBy (\a b -> bySource (greName a) (greName b)) matches)
    fields _ other = other

    isDataParent (RecSelData _) = True
    isDataParent (RecSelPatSyn _) = False
    byParent x y = bySource (recSelParentName x) (recSelParentName y)

    bySource x y = leftmost_smallest (nameSrcSpan x) (nameSrcSpan y)

    sameFile :: Name -> [Name] -> Bool
    sameFile first rest =
      case srcSpanFileName_maybe (nameSrcSpan first) of
        Nothing -> False
        Just file -> all (\n -> nameModule_maybe n == nameModule_maybe first
                         && srcSpanFileName_maybe (nameSrcSpan n) == Just file) rest

-- Note [Stock one-shot for bare boot-only roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Stock bare @-c X.hs-boot@ is a one-shot compile: GHC summarises
-- the exact boot file and compiles it, writing @X.hi-boot@.  It
-- never chases the real implementation @X.hs@.  The pinned
-- downsweep does chase it (@loopSummaries@ in
-- @GHC.Driver.Downsweep@ summarises the non-boot twin of every
-- boot summary), so a boot-only bare invocation routed through
-- the @--make@ load typechecks the sibling: a valid sibling is
-- captured and then refuses the exact-root-closure publication
-- check, and an invalid sibling fails this first step with the
-- error that belongs to the later implementation step
-- (Roles12\/T9204).  Only when every root is an explicit bare
-- @-c@ boot root (the @NoLinkWithGraph@ root list, empty on the
-- explicit @--make@ lane, covers every source by canonical
-- identity) do we instead summarise each root with the pinned
-- @summariseFile@ and compile it one-shot with @compileOne'@,
-- the same scratch session and cleared STG hook as
-- 'compileMissingBootRoots'.  The caller then feeds a graph of
-- exactly those boot summaries through the ordinary no-link
-- report, so source-path guards, boot-row publication and the
-- distinct-output guard are unchanged, and no module is
-- captured (boot files contribute no archive member).  Mixed
-- roots return 'Nothing' and keep the guarded load path
-- untouched.  Summarisation and compile failures propagate as
-- real GHC diagnostics, never dropped.
--
-- Note [Pinned one-shot lookup for boot SOURCE imports]: stock bare
-- @-c@ runs @OneShot@ (@ghc\/Main.hs@ folds @-c@ to @StopBefore@),
-- so @finder_lookupHomeInterfaces@ is true and a
-- @{-# SOURCE #-}@ import (Tc267 step 2) resolves to a published
-- @.hi-boot@ under the user's @-hidir@, or under the import paths
-- when no @-hidir@ was given (@findInstalledHomeModule@) -- never
-- to a sibling source.  This capture session stays @CompManager@,
-- whose finder searches sources, and its @hiDir@ is the scratch
-- dir, whose one-shot branch would search scratch only.  So, only
-- on this lane, each summary's compile opts are patched to the
-- pinned one-shot lookup (@ghcMode = OneShot@, @hiDir@ = the user's
-- parsed @-hidir@ or 'Nothing') before 'compileOne'' derives the
-- typechecker env from @ms_hspp_opts@.  Summarisation keeps the
-- scratch env, so every summary location -- hence every write --
-- stays in scratch and the driver alone publishes; no user flag,
-- outside-root guard or @--make@ machinery changes.  No finder
-- lookup for the imported module has run yet on this lane (no
-- downsweep), so no stale cache entry can shadow the lookup.
compileBootOnlyRoots :: CaptureMode -> Maybe FilePath -> [FilePath] -> String -> [String] -> Maybe BmstgCacheCfg -> FilePath -> G.Ghc (Maybe [ModSummary])
compileBootOnlyRoots mode userHiDir sources optArg flags cacheCfg scratch = case mode of
  NoLinkWithGraph _ bareBootRoots _
    | null bareBootRoots -> pure Nothing
    | otherwise -> do
        -- See Note [Working-dir preflight offsets once, never
        -- chdir]: sources are raw spellings (pinned offsets
        -- them in-session), but summariseFile/canonicalise
        -- here bypass that, so probe the actuals once.
        -- bareBootRoots stay actuals (GhcdMain) for identity.
        let actualSources = map (captureOffset (captureWorkingDir flags)) sources
        rootIds <- liftIO (mapM canonicalizePath bareBootRoots)
        srcIds <- liftIO (mapM canonicalizePath actualSources)
        if all (`elem` rootIds) srcIds
           && all (\s -> ".hs-boot" `isSuffixOf` s) actualSources
          then do
            env <- getSession
            let oneShotDflags df = df { ghcMode = OneShot, hiDir = userHiDir }
                quietEnv = hscSetFlags (oneShotDflags (hsc_dflags env))
                  env { hsc_hooks = (hsc_hooks env) { stgToCmmHook = Nothing } }
            scratchSummaries <- mapM (summariseOneBoot env) actualSources
            let summaries = [ ms { ms_hspp_opts = oneShotDflags (ms_hspp_opts ms) }
                            | ms <- scratchSummaries ]
            let total = length summaries
            flip mapM_ (zip [(1 :: Int) ..] summaries) $ \(idx, ms) -> do
              _hmi <- liftIO (compileOne' Nothing quietEnv ms idx total Nothing
                                emptyHomeModInfoLinkable)
              pure ()
            pure (Just summaries)
          else case cacheCfg of
            -- See Note [One-shot for bare -c boot-sibling roots] and
            -- Note [One-shot for bare -c plain roots].
            Just cfg | [src] <- actualSources
                     , all (`elem` rootIds) srcIds -> do
              sibling <- liftIO (hasBootSibling src)
              if sibling
                then oneShotHs (Just cfg) False src
                else if ".hs" `isSuffixOf` src
                       then oneShotHs (Just cfg) True src
                       else pure Nothing
            _ | [src] <- actualSources
              , all (`elem` rootIds) srcIds
              , ".hs" `isSuffixOf` src -> oneShotHs Nothing True src
            _ -> pure Nothing
  _ -> pure Nothing
  where
    summariseOneBoot env src = do
      r <- liftIO (summariseFile env (hsc_home_unit env) Map.empty src Nothing Nothing)
      case r of
        Left errs -> throwErrors (GhcDriverMessage <$> errs)
        Right ms
          | ms_hsc_src ms == HsBootFile -> pure ms
          | otherwise -> liftIO (ioError (userError
              ("capture: bare -c root is not a .hs-boot file: " ++ src)))
    -- See Note [One-shot for bare -c boot-sibling roots] (sibling
    -- lane, 'plainOnly' false) and Note [One-shot for bare -c plain
    -- roots] (plain lane, 'plainOnly' true): the compile gets a
    -- fresh finder cache over a scratch-only finder tree holding
    -- staged snapshots of verified private .hi files and published
    -- .hi-boot files -- never bcHiDir or the ambient import paths
    -- (cwd), so no unverified .hi fallback and no stale cache entry
    -- can shadow the lookup.  The enclosing capture bracket owns
    -- the scratch tree.  Summarisation keeps the scratch env and
    -- its per-module opts (file pragmas/extensions intact for
    -- parsing and typechecking); only the compile env and the
    -- summary opts are patched to OneShot lookup, exactly as the
    -- sibling lane always did, so failures propagate out of
    -- 'compileOne'' and print with the session (command-line)
    -- DynFlags, never the per-module opts.  On the plain lane a
    -- root with any home dependency (or SOURCE import, or a
    -- self-import) returns 'Nothing' before any finder tree is
    -- made: the caller keeps the guarded graph load untouched.
    oneShotHs :: Maybe BmstgCacheCfg -> Bool -> FilePath -> G.Ghc (Maybe [ModSummary])
    oneShotHs mCfg plainOnly src = do
      env <- getSession
      scratchMs <- summariseOneHs env src
      plainOk <- if plainOnly
                    then rootIsPackageOnly mCfg env src scratchMs
                    else pure True
      if not plainOk
        then pure Nothing
        else do
          finderDir <- liftIO (mkdtemp (scratch </> "finder-"))
          deps <- case mCfg of
                    Just cfg -> verifyPrivateHiDeps cfg optArg flags env finderDir scratchMs
                    Nothing -> pure []
          freshFC <- liftIO initFinderCache
          let hsDflags df = df { ghcMode = OneShot
                               , hiDir = Just finderDir
                               , importPaths = [finderDir] }
              hsEnv = (hscSetFlags (hsDflags (hsc_dflags env)) env)
                        { hsc_FC = freshFC }
              summaries = [ scratchMs
                              { ms_hspp_opts = hsDflags (ms_hspp_opts scratchMs) } ]
          flip mapM_ (zip [(1 :: Int) ..] summaries) $ \(idx, ms) -> do
            -- See Note [One-shot diagnostics before ghcExit].
            liftIO (compileOneShotRoot hsEnv ms idx)
          pure (Just (summaries ++ deps))
    -- True iff every textual import of the root is a package module:
    -- no SOURCE import, no self-import, and no home source or
    -- exposed .hi/.hi-boot for any imported name in the search dirs
    -- or beside the root itself (raw spellings offset once, exactly
    -- as verifyPrivateHiDeps).  Any doubt fails closed here and the
    -- caller keeps the guarded graph load, so probing extra dirs
    -- can only ever demote a plain root to that proven lane.
    rootIsPackageOnly :: Maybe BmstgCacheCfg -> G.HscEnv -> FilePath -> ModSummary -> G.Ghc Bool
    rootIsPackageOnly mCfg env src ms = do
      let rootName = moduleNameString (ms_mod_name ms)
          names = nub [moduleNameString (unLoc n) | (_, _, n) <- ms_textual_imps ms]
          srcNames = [moduleNameString (unLoc n) | n <- ms_srcimps ms]
          baseDirs = case mCfg of
                       Just cfg -> filter (/= bcHiDir cfg)
                                     (importPaths (hsc_dflags env))
                       Nothing -> importPaths (hsc_dflags env)
          -- 'src' is already an offset actual (see actualSources),
          -- so its directory is appended unoffset, exactly as
          -- stageBootFiles appends visited hs-file directories.
          dirs = nub (map (captureOffset (captureWorkingDir flags))
                        (baseDirs ++ ["."])
                      ++ [takeDirectory src])
      hits <- filterM (\name -> liftIO (fmap or (mapM doesFileExist
                        [d </> moduleSlashes name ++ ext
                        | d <- dirs, ext <- [".hs", ".lhs", ".hi", ".hi-boot"]])))
                names
      pure (null hits && null srcNames && rootName `notElem` names)

    summariseOneHs env src = do
      r <- liftIO (summariseFile env (hsc_home_unit env) Map.empty src Nothing Nothing)
      case r of
        Left errs -> throwErrors (GhcDriverMessage <$> errs)
        Right ms
          | ms_hsc_src ms == HsSrcFile -> pure ms
          | otherwise -> liftIO (ioError (userError
              ("capture: bare -c root is not a .hs file: " ++ src)))
-- Note [One-shot for bare -c boot-sibling roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Roles12\/T9204 steps 2-3 are plain bare @-c@ on one normal
-- @.hs@ root beside a published @.hi-boot@: stock OneShot reads
-- that boot interface (step 2, via a @SOURCE@ import) and the
-- preceding step's @.hi@ (step 3, a normal import), then reports
-- the real boot role conflict (GHC-15843) exactly once.  Routed
-- through the @--make@ downsweep instead, step 2 chases the boot
-- twin's implementation source and fails with the wrong file's
-- error.  So, only when every gate holds -- bare roots (no
-- explicit @--make@, see GhcdMain), exactly one @HsSrcFile@ root,
-- an eligible verified BMSTG cache lane ('cacheCfg', hence no
-- custom output dirs), and a @.hi-boot@ sibling beside the source
-- -- summarise that one file, verify every private @.hi@ the
-- compile may read ('verifyPrivateHiDeps': 'currentBmstgSeal' +
-- 'loadBmstgCache' bind source, flags, epoch, own @.hi@ and
-- object, refusing unverified reuse), and 'compileOne'' it
-- OneShot with the capture hook retained.  Verification also
-- stages, into a scratch-only finder tree under the private cache
-- namespace, a byte-identical snapshot of every verified private
-- @.hi@ (SHA-256 checked against its seal @bsHiSha@) plus the
-- actually published @.hi-boot@ for the root (self-boot) and every
-- @SOURCE@ import (identity checked by SHA-256 of the copied
-- bytes).  The patched opts set @hiDir@ to that tree alone and the
-- import paths to it alone, so the pinned finder still owns
-- resolution but can see only staged verified interfaces -- never
-- the ambient import paths, a cwd @.hi@ fallback, or a stale cache
-- entry.  A home dependency (source or exposed interface in the
-- search dirs) with no verified private @.hi@ and no staged
-- published @.hi-boot@ refuses fail-closed instead of being
-- skipped.  The compile runs with a fresh finder cache:
-- 'summariseFile' plants the root in the session finder cache at
-- @bcHiDir/<Mod>.hi@, and the self-boot lookup (@tcHiBootIface@,
-- @IsBoot@) would then resolve to @bcHiDir/<Mod>.hi-boot@ --
-- absent whenever step 1 ran on its uncached @.hs-boot@ adapter
-- lane (only the cwd copy was published) -- silently losing the
-- boot check; the staged self-boot snapshot in the fresh tree
-- restores it.  The interface the compile writes still goes to
-- the summary location under @bcHiDir@.  The
-- caller feeds the single
-- summary through the ordinary graph report and cache apply, so
-- publication and sealing are unchanged.  Any failed gate
-- returns 'Nothing' and keeps the guarded load path untouched.
--
-- Note [One-shot for bare -c plain roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Stock bare @-c T14887.hs@ (likewise T19361/T19627) is OneShot:
-- failures print with the session (command-line) DynFlags, so a
-- file pragma such as @OPTIONS_GHC -fprint-explicit-kinds@, or a
-- semantic extension such as @LinearTypes@ / @NoStarIsType@,
-- never colours the diagnostic, while the same flag on the
-- command line still does.  Routed through the @--make@ load
-- instead, failures print with the per-module @ms_hspp_opts@ and
-- every such pragma leaks into the output.  So, only on the
-- bare lane (no explicit @--make@: the bare-root list, see
-- GhcdMain) with exactly one @.hs@ root and no @.hi-boot@ sibling
-- (the sibling lane above owns that shape unchanged), and only
-- when the root imports package modules only
-- ('rootIsPackageOnly': any SOURCE or self import demotes, and
-- no home source or exposed interface for an imported name in
-- the search dirs or beside the root itself), summarise the one
-- file -- per-module opts intact, so pragmas and extensions
-- still parse and typecheck -- and 'compileOne'' it OneShot on
-- the sibling lane's fresh finder cache over a scratch-only
-- finder tree ('oneShotHs' with 'plainOnly' true).  With a
-- verified cache lane the deps still go through
-- 'verifyPrivateHiDeps' first; without one there is nothing
-- home to verify.  Any failed gate returns 'Nothing' and keeps
-- the guarded load path untouched, exactly as before; explicit
-- @--make@ passes no bare roots and is never routed here.  Boot
-- roots keep Note [Stock one-shot for bare boot-only roots] and
-- the sibling lane above, untouched.
--
-- Note [Plain one-shot and stage-persistence levels]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- With @ImplicitStagePersistence@ off (@ExplicitLevelImports@, or
-- @NoImplicitStagePersistence@), the pinned solver computes the
-- levels at which an imported instance is visible by querying
-- @hsc_mod_graph@ (@mgQueryZero@ in @GHC.Tc.Solver.Monad@).  Stock
-- one-shot (@runHscPhase@ in @GHC.Driver.Pipeline.Execute@) therefore
-- installs the real graph before compiling: a lazy
-- @downsweepThunk@ over the single root summary, then
-- @setModuleGraph@ under the env that compiles it.  'compileOne''
-- alone installed nothing here, so every query answered
-- @levels {}@ (SI26/SI29/LiftErrMsg).  'compileOneShotRoot' now does
-- exactly the stock pair, under this lane's already-isolated env --
-- OneShot opts, fresh finder cache, scratch-only finder tree -- so
-- the downsweep resolves through the same restricted paths as the
-- compile itself and a level-sensitive root keeps the one-shot
-- lane (and its session-flag diagnostics) instead of demoting to
-- the guarded graph load.  The thunk is forced only if the solver
-- actually queries the graph, as upstream.
hasBootSibling :: FilePath -> IO Bool
hasBootSibling src = do
  r <- try (listDirectory (takeDirectory src)) :: IO (Either IOException [FilePath])
  pure (either (const False) (any (".hi-boot" `isSuffixOf`)) r)

moduleSlashes :: String -> String
moduleSlashes = map (\c -> if c == '.' then '/' else c)

-- | Verify, before any use, every private-cache @.hi@ reachable
-- from the root's textual imports (transitively), and stage into
-- the scratch finder tree only: a SHA-checked snapshot of each
-- verified private @.hi@, plus the actually published @.hi-boot@
-- for the root (self-boot) and every @SOURCE@ import.  A present
-- private @.hi@ must verify against its matching source, semantic
-- flags, epoch and object, fail closed.  A home dependency with
-- no verified private @.hi@ (normal import) refuses fail-closed
-- even if an unverified exposed @.hi@ sits in the search dirs --
-- it is never skipped for the finder to fall back to.  Package
-- imports (no home source or exposed interface) are left to
-- GHC's own diagnostics.
-- Note [Verified dependencies in one-shot archives]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- In a sequence of bare -c commands for A, B importing A, then Top
-- importing B, the finder needs A.hi, but JVM lowering also needs A's
-- definitions to resolve calls in B. Return the verified home summaries
-- for the archive graph. Only the requested root goes to compileOne'.
-- applyBmstgCache fills the other nodes from checked BMSTG, and the
-- normal no-link publisher follows the graph to emit the requested
-- archive only. SOURCE edges lead to interfaces, never code providers.
verifyPrivateHiDeps :: BmstgCacheCfg -> String -> [String] -> G.HscEnv -> FilePath -> ModSummary -> G.Ghc [ModSummary]
-- The root itself is seeded as seen: a cyclic import back to the
-- root (Roles12a's SOURCE import at step 3) reads the root's
-- .hi-boot, never a private .hi of the root, so verifying the
-- root as its own dependency could only refuse spuriously.
verifyPrivateHiDeps cfg optArg flags env finderDir rootMs = do
  (verified, visited) <- walk [rootName] [rootMs]
  mapM_ stageVerifiedHi verified
  stageBootFiles rootName visited
  pure [ms | ms <- visited, ms_mod_name ms /= ms_mod_name rootMs]
  where
    rootName = moduleNameString (ms_mod_name rootMs)
    walk _ [] = pure ([], [])
    walk seen (ms : rest) = do
      -- Two imports of one module need just one sealed provider.
      let imports = Map.fromList [(unLoc n, imp) | imp@(_, _, n) <- ms_textual_imps ms]
      deps <- mapM (verifyOne ms seen) (Map.elems imports)
      (moreV, moreVisited) <- walk (seen ++ [n | (n, _, _) <- deps])
                                   (rest ++ [s | (_, _, Just s) <- deps])
      pure ([(n, sha) | (n, Just sha, _) <- deps] ++ moreV, ms : moreVisited)
    stageVerifiedHi (name, hiSha) = liftIO (stageCopy
      (bcHiDir cfg </> moduleSlashes name ++ ".hi")
      (finderDir </> moduleSlashes name ++ ".hi")
      (Just hiSha) name)
    verifyOne ms seen (_lvl, _pq, lname) = do
      let name = moduleNameString (unLoc lname)
      if name `elem` seen
        then pure (name, Nothing, Nothing)
        else do
          have <- liftIO (doesFileExist
                    (bcHiDir cfg </> moduleSlashes name ++ ".hi"))
          if not have
            then checkMissing ms name
            else do
              msrc <- liftIO (findDepSource name)
              case msrc of
                Nothing -> liftIO (ioError (userError
                  ("bmstg-cache: dependency " ++ name
                   ++ " has a private .hi but no matching source"
                   ++ " (refusing unverified .hi reuse)")))
                Just src -> do
                  r <- liftIO (summariseFile env (hsc_home_unit env)
                                 Map.empty src Nothing Nothing)
                  case r of
                    Left errs -> throwErrors (GhcDriverMessage <$> errs)
                    Right msD -> do
                      unless (ms_mod_name msD == unLoc lname &&
                              ml_hi_file (ms_location msD) ==
                                (bcHiDir cfg </> moduleSlashes name ++ ".hi")) $
                        liftIO (ioError (userError
                          ("bmstg-cache: private interface identity mismatch for " ++ name)))
                      sealR <- liftIO (currentBmstgSeal cfg optArg flags msD)
                      case sealR of
                        Left e -> liftIO (ioError (userError e))
                        Right seal -> do
                          loadR <- liftIO (loadBmstgCache cfg seal
                                             (cachePathOf msD)
                                             (ml_obj_file (ms_location msD)) name)
                          case loadR of
                            Left e -> liftIO (ioError (userError e))
                            Right _ -> pure (name, Just (bsHiSha seal), Just msD)
    -- No private .hi: a @SOURCE@ import is satisfied by staging
    -- its published .hi-boot below; any other home dependency
    -- (source file or exposed interface in the search dirs, cwd
    -- included) refuses -- never an unverified fallback.
    checkMissing ms name
      | name `elem` [moduleNameString (unLoc n) | n <- ms_srcimps ms] =
          pure (name, Nothing, Nothing)
      | otherwise = do
          msrc <- liftIO (findDepSource name)
          mexposed <- liftIO (findExposedHi name)
          case (msrc, mexposed) of
            (Nothing, Nothing) -> pure (name, Nothing, Nothing)
            _ -> liftIO (ioError (userError
                  ("bmstg-cache: dependency " ++ name
                   ++ " has no verified private .hi"
                   ++ " (refusing unverified .hi reuse)")))
    stageBootFiles rn visited = do
      let srcNames = nub [moduleNameString (unLoc n)
                          | v <- visited, n <- ms_srcimps v]
          dirs = nub (searchDirs ++ [takeDirectory p
                          | v <- visited
                          , Just p <- [ml_hs_file (ms_location v)]])
      mapM_ (stageBoot srcNames dirs) (nub (rn : srcNames))
    stageBoot srcNames dirs name = do
      mpub <- liftIO (findPublishedBoot name dirs)
      case mpub of
        Nothing
          | name `elem` srcNames ->
              liftIO (ioError (userError
                ("bmstg-cache: SOURCE dependency " ++ name
                 ++ " has no published .hi-boot"
                 ++ " (refusing unverified .hi reuse)")))
          | otherwise -> pure ()
        Just pub -> liftIO (stageCopy pub
          (finderDir </> moduleSlashes name ++ ".hi-boot") Nothing name)
    -- See Note [Working-dir preflight offsets once, never
    -- chdir]: dflags importPaths are raw spellings (the
    -- pinned Finder augments them in-session, but the direct
    -- doesFileExist probes below bypass it), so offset once
    -- here; absolute paths pass through untouched.
    searchDirs = map (captureOffset (captureWorkingDir flags))
                   (nub (filter (/= bcHiDir cfg)
                        (importPaths (hsc_dflags env) ++ ["."])))
    findDepSource name = do
      let cands = [ d </> moduleSlashes name ++ ext
                  | d <- searchDirs, ext <- [".hs", ".lhs"] ]
      hits <- filterM doesFileExist cands
      pure (case hits of
              (h : _) -> Just h
              [] -> Nothing)
    findExposedHi name = do
      let cands = [ d </> moduleSlashes name ++ ext
                  | d <- searchDirs, ext <- [".hi", ".hi-boot"] ]
      hits <- filterM doesFileExist cands
      pure (case hits of
              (h : _) -> Just h
              [] -> Nothing)
    findPublishedBoot name dirs = do
      let cands = [ d </> moduleSlashes name ++ ".hi-boot" | d <- dirs ]
      hits <- filterM doesFileExist cands
      case hits of
        (h : _) -> pure (Just h)
        [] -> pure Nothing
    -- Copy @src@ to @dest@ inside the finder tree, verifying the
    -- copied bytes by SHA-256: against 'Just' @expected@ (the
    -- seal's @bsHiSha@ for a verified private .hi), else against
    -- the source bytes' own SHA (published .hi-boot identity).
    stageCopy src dest mExpected name = do
      bytes <- BS.readFile src
      let srcSha = toHexLower (sha256 bytes)
          expected = maybe srcSha id mExpected
      if BS.null bytes || srcSha /= expected
        then ioError (userError ("bmstg-cache: invalid interface for " ++ name))
        else do
          r <- try (do createDirectoryIfMissing True (takeDirectory dest)
                       BS.writeFile dest bytes)
               :: IO (Either IOException ())
          case r of
            Left e -> ioError (userError
              ("bmstg-cache: cannot stage interface for " ++ name ++ ": " ++ show e))
            Right () -> do
              dstShaR <- readSha dest
              case dstShaR of
                Left e -> ioError (userError e)
                Right dstSha
                  | dstSha == expected -> pure ()
                  | otherwise -> ioError (userError
                      ("bmstg-cache: staged interface SHA mismatch for " ++ name))

-- An isolated --make boot summary can legitimately have no interface.
-- Only that case can be skipped. Propagate other I/O errors and interrupts.
readBootInterface :: ModSummary -> IO BS.ByteString
readBootInterface ms = do
  r <- try (BS.readFile (ml_hi_file (ms_location ms)))
    :: IO (Either IOException BS.ByteString)
  case r of
    Right bs
      | BS.null bs -> ioError (userError "empty boot interface")
      | otherwise -> pure bs
    Left e
      | isDoesNotExistError e -> pure BS.empty
      | otherwise -> throwIO e

-- | Report the genuine interface bytes before scratch cleanup.
bootInterfaceRows :: ModuleGraph -> G.Ghc [(FilePath, String, BS.ByteString)]
bootInterfaceRows graph =
  mapM (\ms -> do
    bytes <- liftIO (readBootInterface ms)
    let path = case ml_hs_file (ms_location ms) of
          Just p -> p
          Nothing -> ""
    pure (path, moduleNameString (ms_mod_name ms), bytes))
    [ms | ms <- mgModSummaries graph
        , ms_hsc_src ms == HsBootFile
        , Just _path <- [ml_hs_file (ms_location ms)]]

-- | Object paths for the batch messager only. The 'ModSummary' stored
-- in the graph (and therefore the files GHC writes) is not updated.
-- 'mkHomeModLocation' is the downsweep helper: no object directory
-- keeps the source basename, and a user directory uses the module
-- name. A boot summary gains the '-boot' suffix there.
projectObjectPath :: Maybe FilePath -> G.HscEnv -> ModuleGraphNode -> ModuleGraphNode
projectObjectPath userOdir env node@(ModuleNode edges (ModuleNodeCompile ms))
  | Just src <- ml_hs_file (ms_location ms) =
      let env' = hscSetActiveUnitId (mgNodeUnitId node) env
          dflags = hsc_dflags env'
          (basename, extension) = splitExtension src
          fopts = (initFinderOpts dflags) { finder_objectDir = fmap unsafeEncodeUtf userOdir }
          projected = mkHomeModLocation fopts (ms_mod_name ms)
                        (unsafeEncodeUtf basename) (unsafeEncodeUtf extension)
                        (ms_hsc_src ms)
          loc = (ms_location ms)
            { ml_obj_file_ospath = ml_obj_file_ospath projected
            , ml_dyn_obj_file_ospath = ml_dyn_obj_file_ospath projected
            }
      in ModuleNode edges (ModuleNodeCompile (ms { ms_location = loc }))
  | otherwise = node
projectObjectPath _ _ node@(ModuleNode _ ModuleNodeFixed{}) = node
projectObjectPath _ _ node@(InstantiationNode _ _) = node
projectObjectPath _ _ node@(LinkNode _ _) = node
projectObjectPath _ _ node@(UnitNode _ _) = node

-- | The batch progress messager 'G.load' uses.
batchMessager :: G.Ghc Messager
batchMessager = do
  env <- getSession
  pure (if Set.size (hsc_all_home_unit_ids env) > 1 then batchMultiMsg else batchMsg)

-- | The module's LFInfo from the actual post-STG bindings.
stgLFInfos :: Platform -> [CgStgTopBinding] -> ModuleLFInfos
stgLFInfos platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos (StgTopLifted (StgNonRec binder rhs)) = [(idName binder, stgRhsLFInfo platform binder rhs)]
    lfInfos (StgTopLifted (StgRec pairs)) =
      [(idName binder, stgRhsLFInfo platform binder rhs) | (binder, rhs) <- pairs]
    lfInfos (StgTopStringLit binder _) = [(idName binder, mkLFStringLit)]

-- | LFInfo for one right-hand side.
stgRhsLFInfo :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
stgRhsLFInfo platform binder rhs = case rhs of
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con

-- Note [rtsopt150 malformed joined -rtsopts mode diagnostic]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A misspelt joined mode (@-rtsopts=somw@, driver:T11789b) is not in
-- GHC's flag table, so @parseDynamicFlags@ leaves it in @leftover@
-- beside any other unrecognised tokens. Upstream @ghc@ then renders
-- GHC's own unrecognised-flag diagnostic for the leftover set
-- (@GHC.Driver.Session.Lint.unknownFlagsErr@ in ghc-bin, reached
-- from @Main.checkOptions@): per flag, the flag itself plus the
-- fuzzy suggestions computed by the pinned library's
-- 'flagSuggestions' over 'allNonDeprecatedFlags', thrown as a
-- 'UsageError' whose 'show' appends GHC's short usage line (see
-- Note [Flag-parse GhcExceptions are reported, not refused] above).
-- Lint lives in ghc-bin and is not linkable here, so this mirrors
-- its one-flag assembly exactly while every suggestion is computed
-- by the pinned GHC API -- no diagnostic text is invented locally.
-- Gated to leftovers carrying a malformed @-rtsopts=@ mode (same
-- grammar as GhcdMain @malformedRtsoptsFlag@): every other leftover
-- keeps the existing fail-closed refusal above.
isMalformedRtsoptsFlag :: String -> Bool
isMalformedRtsoptsFlag a = case stripPrefix "-rtsopts=" a of
  Just p -> not (null p)
         && p `notElem` ["all", "some", "none", "ignore", "ignoreAll"]
         && all (\c -> ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')) p
  Nothing -> False

unknownFlagText :: String -> String
unknownFlagText f =
    "unrecognised flag: " ++ f ++ "\n" ++
    (case flagSuggestions (nubSort allNonDeprecatedFlags) f of
       [] -> ""
       suggs -> "did you mean one of:\n" ++ unlines (map ("  " ++) suggs))

-- | Frontend tokens forwarded to the GHC session, as opposed to the
-- driver plumbing (@-j@, @-package@, @-package-db@,
-- @-hide-all-packages@) 'captureSources' adds around them. The driver
-- gatekeeps the exact spellings (GhcdMain @frontendFlag@); this only
-- classifies what already reached @flags@ for the recorded
-- @siOptFlags@.
isFrontendFlag :: String -> Bool
isFrontendFlag f
  -- Safe Haskell trust spellings (GhcdMain Note [Safe Haskell trust
  -- flags on the compile doors]): exact pair starts, =-joined forms
  -- and the two NoArg toggles record in siOptFlags like every other
  -- forwarded token; the bare operand token itself drops exactly
  -- like other pair operands. Without these, -trust/-trust= forms
  -- (neither -X/-f/-d/-W-led) vanished from the recorded options.
  | f `elem` ["-trust", "-distrust", "-fpackage-trust"
             , "-distrust-all-packages"] = True
  | take 7 f == "-trust=" || take 10 f == "-distrust=" = True
  | take 2 f `elem` ["-X", "-f", "-d", "-W"] = True
  | otherwise = f `elem` ["-no-user-package-db", "-rtsopts"]

lintText :: LintError -> String
lintText err = "[" ++ lintScope err ++ "] " ++ lintMessage err
