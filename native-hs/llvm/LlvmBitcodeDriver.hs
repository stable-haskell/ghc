-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Standalone driver that compiles Haskell modules with GHC's own
-- frontend and pipeline but intercepts code generation at the
-- 'cmmToRawCmmHook' seam: every module's 'RawCmmGroup' stream is fed
-- directly into 'CmmLlvmToBitcode', writing @DIR/<Module>.bc@ with the
-- pure-Haskell bitcode writer. No @.ll@ text is pretty-printed and no
-- external @llvm-as@/@opt@/@llc@ process runs on the bitcode path.
--
-- The session forces the LLVM backend (@-fllvm@, overriding any caller
-- backend flag) because only the LLVM Cmm pipeline performs proc-point
-- splitting: every return address gets its own split procedure with a
-- concrete info table, exactly like GHC's own LLVM backend. The NCG
-- pipeline instead attaches continuation info tables to unsplit
-- procedures, whose mid-procedure code addresses the lowering cannot
-- name (lowering an NCG session yields an undefined @cNN_info@
-- reference that fails at link time). Downstream codegen still writes
-- valid @.hi@ interfaces: the hook yields an empty 'RawCmmGroup'
-- stream (like @--jstg-only@), and a 'runPhaseHook' neutralizes every
-- downstream LLVM object phase (@T_LlvmOpt@, @T_LlvmLlc@,
-- @T_LlvmMangle@, @T_LlvmAs@, plus @T_As@ and @T_MergeForeign@
-- defensively) by returning the input path unchanged, so zero
-- external @opt@/@llc@/@as@ processes spawn and @PATH=""@ succeeds.
-- Downstream scratch objects are never used.
--
-- Usage:
--
-- > llvm-bitcode-driver [--ghc-libdir DIR] [--ghc-bin GHC] [--clang-bin CLANG] \
-- >   --bitcode-out DIR [--thinlto] [-ddump-bitcode] \
-- >   [--compile-obj OUT.o] [--link-exe OUT] GHC-FLAGS... MODULES...
-- >
-- > llvm-bitcode-driver --from-bmstg IN.bmstg --target=llvm -o OUT.bc \
-- >   [--compile-obj OUT.o] [--link-exe OUT] [--clang-bin CLANG]
--
-- Exit status: 0 success; 1 compilation (or link) failed; 2 usage error.
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef
import Data.List (sort, stripPrefix)
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), (<.>), takeDirectory)
import System.IO (hPutStrLn, stderr, stdout)
import System.Process (readProcessWithExitCode)

import qualified GHC as G
import GHC.Cmm (CmmGroupSRTs, RawCmmGroup)
import GHC.Cmm.Info (cmmToRawCmm)
import qualified GHC.Data.Stream as Stream
import GHC.CmmToLlvm.Config (LlvmCgConfig (..), LlvmConfig (..), LlvmTarget (..))
import GHC.Data.Stream (StreamS (..))
import GHC.Driver.Config.CmmToLlvm (initLlvmCgConfig)
import GHC.Driver.DynFlags (initSDocContext)
import GHC.Driver.Env (hsc_hooks, hsc_logger, hsc_llvm_config)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.LlvmConfigCache (LlvmConfigCache, initLlvmConfigCache)
import qualified GHC.Driver.Make as Make
import GHC.Driver.Monad (getSession, modifySession)
import GHC.Driver.Pipeline (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Session
  ( DynFlags (..)
  , GeneralFlag (..)
  , bmiVersion
  , gopt
  , gopt_set
  , platformMisc
  , platformMisc_llvmTarget
  , targetPlatform
  , targetProfile
  )
import GHC.Platform (Arch (..), platformArch)
import GHC.Utils.Outputable (PprStyle (PprCode))
import GHC.Types.Error (isEmptyMessages, mkUnknownDiagnostic)
import GHC.Types.SourceError (throwErrors)
import GHC.Types.SourceFile (HscSource (..))
import GHC.Types.SrcLoc (noLoc, unLoc)
#if __GLASGOW_HASKELL__ >= 910
import GHC.Types.Unique.DSM (UniqDSMT, initDUniqSupply, runUDSMT)
#else
import GHC.Types.Unique.Supply (mkSplitUniqSupply)
#endif
import GHC.Unit.Module (Module, moduleName, moduleNameString)
import GHC.Unit.Module.ModSummary (ModSummary, ms_hsc_src)
import GHC.Utils.Logger (Logger)

import CmmLlvmToBitcode
  (bitcodeSummary, cmmStreamToBitcodeThin, requireWellFormedTriple)
import LlvmBitcodeAst
  ( LlvmAlias (..)
  , LlvmFunc (..)
  , LlvmGlobal (..)
  , LlvmModule (..)
  )
import LlvmBitcodeWriter (encodeModuleChecked, mergeModules, pinnedDataLayout)
#if defined(WITH_MSTG_PIPE)
-- Note [W278 --from-bmstg mode]: the @.bmstg -> .bc@ lowering lives in
-- 'MstgToLlvmBitcode' over 'native-hs/mstg' + 'native-hs/jstg', which
-- the plain Cmm-driver builds (Makefile @check-llvm-bitcode-build@,
-- w223 triad) do not put on the include path. The mode is therefore
-- compiled only under @WITH_MSTG_PIPE@ (same macro as
-- @MstgLlvmDriver@); without it @--from-bmstg@ is refused fail-closed
-- and the Cmm mode is byte-for-byte the pre-W278 driver.
import qualified Jstg.Ast as Ast
import MstgBridge (toJstgDoc)
import MstgCodec (thawAny)
import MstgToLlvmBitcode
  ( InfoLayout (..)
  , lowerDocWithLayoutTarget
  , resolveTargetLayout
  , stripDeadMetadataBinds
  )
import System.Info (os)
#endif

-- Note [W223 GHC 9.8/9.14 Compat]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'PINNED_GHC' falls back to GHC 9.8.4 where the pinned 9.14 toolchain
-- is absent, so this driver compiles under both compilers (see
-- Note [W214 GHC 9.8/9.14 Compat] in 'CmmLlvmToBitcode' for the
-- lowering-side split, which uses the exact same
-- @#if __GLASGOW_HASKELL__ >= 910@ pattern). Only the GHC-API
-- embedding differs across the 9.10 boundary:
--
-- * 'cmmToRawCmm' streams run in 'UniqDSMT IO' on 9.10+
--   ('GHC.StgToCmm.CgUtils.CgStream') but in plain 'IO' on 9.8;
-- * the 9.10+ hook drains the stream inside 'runUDSMT' with a
--   'DUniqSupply', while on 9.8 the stream is already 'IO' and the
--   supply for 'cmmStreamToBitcodeThin' comes from
--   'mkSplitUniqSupply' (ignored by the 9.8 lowering entry);
-- * 'LlvmCgConfig' may or may not carry 'llvmCgAvxEnabled' even at
--   the same @__GLASGOW_HASKELL__ == 908@: verified w233, the macOS
--   Nix GHC 9.8.4 @Config.hi@ omits the field while the Linux NixOS
--   GHC 9.8.4 @Config.hi@ (@x86_64-linux-9@ @job-1655@,
--   @ghc --show-iface@) includes @llvmCgAvxEnabled :: !GHC.Types.Bool@;
--   pinned 9.14 always carries it. A
--   @#if __GLASGOW_HASKELL__ >= 910@ field/import guard therefore
--   cannot cover all three shapes; 'mkLlvmCgConfig' instead starts
--   from 'GHC.Driver.Config.CmmToLlvm.initLlvmCgConfig' (identical
--   @Logger -> LlvmConfigCache -> DynFlags -> IO LlvmCgConfig@
--   signature on 9.8.4 and 9.14, confirmed by @:browse@ on both) and
--   overrides only portable fields via record update, never naming
--   the AVX slot. No CPP, no @-DHAVE_LLVM_CG_AVX_ENABLED@ Makefile
--   probe, and standalone driver builds stay flag-free on every
--   compiler.
-- * 'T_LlvmAs' exists only on 9.10+;
-- * 'Make.depanalE' takes a diagnostic wrapper on 9.10+ but
--   @[ModuleName] -> Bool@ on 9.8.
--
-- Note [W233 job-1655 RCA]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @x86_64-linux-9@ log reported
-- @Constructor 'LlvmCgConfig' does not have the required strict
-- field(s): llvmCgAvxEnabled@ under a compiler identifying as GHC
-- 9.8.4. An earlier hypothesis (Note [W230 job-1650 RCA] on a side
-- branch) blamed host package-db skew -- CPP at 908 versus a >= 9.10
-- @ghc@ library -- because the reference @ghc-9.8.4-release@ source
-- and the macOS Nix 9.8.4 @Config.hi@ both lack the field. Hard
-- evidence from @job-1655@ overturns that: @ghc --show-iface@ on the
-- Linux NixOS GHC 9.8.4 (@/nix/store/zga58asrkd0znfb030lgqvxzz0fpc6pc-ghc-9.8.4@,
-- @__GLASGOW_HASKELL__ == 908@, @ghc-pkg list ghc == ghc-9.8.4@)
-- PROVES its @LlvmCgConfig@ DOES carry @llvmCgAvxEnabled@. The field
-- varies per 9.8.4 build (present on Linux NixOS, absent on macOS
-- Nix), so the version-CPP guard under-constructed the constructor
-- there with no skew required. The 'initLlvmCgConfig' fix above
-- handles every shape because it never names the field.
#if __GLASGOW_HASKELL__ >= 910
type PipeM = UniqDSMT IO
#else
type PipeM = IO
#endif

-- ---------------------------------------------------------------------------
-- * Baked pinned-toolchain defaults (overridable on the command line)
-- ---------------------------------------------------------------------------

-- | Pinned GHC lib dir (never @frontend/@ or @nix/@: a plain default).
defaultLibdir :: FilePath
defaultLibdir =
  "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"

-- | Pinned GHC binary, used for the final native link (RTS resolution).
defaultGhcBin :: FilePath
defaultGhcBin =
  "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"

-- | Pinned clang wrapper, used for @.bc -> .o@ compilation.
defaultClangBin :: FilePath
defaultClangBin =
  "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"

-- ---------------------------------------------------------------------------
-- * Options
-- ---------------------------------------------------------------------------

data Opts = Opts
  { optLibdir :: !FilePath
  , optGhcBin :: !FilePath
  , optClangBin :: !FilePath
  , optBitcodeOut :: !(Maybe FilePath)
  , optThinLto :: !Bool
  , optDumpBitcode :: !Bool
  , optCompileObj :: !(Maybe FilePath)
  , optLinkExe :: !(Maybe FilePath)
  , optLinkBc :: !(Maybe FilePath)
  , optFromBmstg :: !(Maybe FilePath)
  , optOptLevel :: !(Maybe Int)
  , optTargetName :: !(Maybe String)
  , optOutputBc :: !(Maybe FilePath)
  , optRest :: ![String]
  }

defaultOpts :: Opts
defaultOpts = Opts
  { optLibdir = defaultLibdir
  , optGhcBin = defaultGhcBin
  , optClangBin = defaultClangBin
  , optBitcodeOut = Nothing
  , optThinLto = False
  , optDumpBitcode = False
  , optCompileObj = Nothing
  , optLinkExe = Nothing
  , optLinkBc = Nothing
  , optFromBmstg = Nothing
  , optOptLevel = Nothing
  , optTargetName = Nothing
  , optOutputBc = Nothing
  , optRest = []
  }

-- Note [W279 LLVM Pipe -O Determinism]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @-O0@/@-O1@/@-O2@/@-O@ ride both driver modes (mirroring
-- @MstgLlvmDriver@'s pipe opt levels): last wins, recorded in
-- 'optOptLevel'. In @--from-bmstg@ mode optimization already
-- happened upstream in MSTG, so the level is echoed but lowering
-- via 'encodeModuleChecked' is unchanged -- every spelling emits
-- bit-identical @.bc@; the level only reaches the optional clang
-- @--compile-obj@/@--link-exe@ legs (default @-O2@ when absent).
-- In Cmm mode the level is re-emitted to GHC's own flags. Any
-- other @-O*@ spelling (@-O3@, @-Os@, ...) is refused fail-closed.
optLevelFlag :: Opts -> [String]
optLevelFlag o = case optOptLevel o of
  Nothing -> []
  Just n -> ["-O" ++ show n]

#if defined(WITH_MSTG_PIPE)
clangOptFlag :: Opts -> String
clangOptFlag o = case optOptLevel o of
  Nothing -> "-O2"
  Just n -> "-O" ++ show n
#endif

-- | Names of driver-owned options set to an empty value (see
-- Note [W288 empty separate-arg values] in 'parseOpts').
emptyOptFields :: Opts -> [String]
emptyOptFields o =
  [n | (n, v) <- [ ("--ghc-libdir", optLibdir o), ("--ghc-bin", optGhcBin o)
                 , ("--clang-bin", optClangBin o) ], null v]
  ++ [n | (n, Just v) <- [ ("--bitcode-out", optBitcodeOut o)
                         , ("--compile-obj", optCompileObj o)
                         , ("--link-exe", optLinkExe o)
                         , ("--link-bc", optLinkBc o)
                         , ("--from-bmstg", optFromBmstg o)
                         , ("--target", optTargetName o)
                         , ("-o", optOutputBc o) ], null v]

parseOpts :: [String] -> Either String Opts
parseOpts = go defaultOpts
  where
    go o = \case
      -- Note [W288 empty separate-arg values]: the @--flag=Value@
      -- spellings refuse empty values at their guards above; the
      -- separate-arg spellings (@--flag \"\"@) are refused here in one
      -- post-parse sweep, so no empty path or target reaches the
      -- compile/link lanes regardless of spelling.
      [] -> case emptyOptFields o of
              (n : _) -> Left (n ++ " needs a non-empty value")
              [] -> Right o {optRest = reverse (optRest o)}
      "--ghc-libdir" : d : xs -> go o {optLibdir = d} xs
      "--ghc-bin" : d : xs -> go o {optGhcBin = d} xs
      "--clang-bin" : d : xs -> go o {optClangBin = d} xs
      "--bitcode-out" : d : xs -> go o {optBitcodeOut = Just d} xs
      "--thinlto" : xs -> go o {optThinLto = True} xs
      "-ddump-bitcode" : xs -> go o {optDumpBitcode = True} xs
      "--compile-obj" : d : xs -> go o {optCompileObj = Just d} xs
      "--link-exe" : d : xs -> go o {optLinkExe = Just d} xs
      "--link-bc" : d : xs -> go o {optLinkBc = Just d} xs
      "-O0" : xs -> go o {optOptLevel = Just 0} xs
      "-O1" : xs -> go o {optOptLevel = Just 1} xs
      "-O2" : xs -> go o {optOptLevel = Just 2} xs
      "-O" : xs -> go o {optOptLevel = Just 1} xs
      "--from-bmstg" : d : xs -> go o {optFromBmstg = Just d} xs
      "--target" : t : xs -> go o {optTargetName = Just t} xs
      "-o" : d : xs -> go o {optOutputBc = Just d} xs
      [flag]
        | flag `elem` ["--ghc-libdir", "--ghc-bin", "--clang-bin",
                       "--bitcode-out", "--compile-obj", "--link-exe",
                       "--link-bc", "--from-bmstg", "--target", "-o"] ->
          Left (flag ++ " needs an argument")
      f : xs
        -- Note [W288 empty --flag= values]: @--target=@ and
        -- @--from-bmstg=@ used to store @Just \"\"@ and fail later
        -- (usage exit 2 vs file-not-found exit 1) depending on the
        -- lane. Empty values now refuse at parse time, uniformly
        -- exit 2, before any file is touched.
        | Just d <- stripPrefix "--from-bmstg=" f ->
            if null d
            then Left "--from-bmstg= needs a non-empty path"
            else go o {optFromBmstg = Just d} xs
        | Just t <- stripPrefix "--target=" f ->
            if null t
            then Left "--target= needs a non-empty target name"
            else go o {optTargetName = Just t} xs
        | take 2 f == "-O" ->
            Left ("unknown optimization level: " ++ f
                  ++ " (want -O0, -O1, -O2 or -O)")
        | otherwise -> go o {optRest = f : optRest o} xs

usage :: String -> IO a
usage msg = do
  hPutStrLn stderr ("llvm-bitcode-driver: " ++ msg)
  hPutStrLn stderr ("usage: llvm-bitcode-driver [--ghc-libdir DIR] [--ghc-bin GHC]"
    ++ " [--clang-bin CLANG] --bitcode-out DIR [--thinlto] [-ddump-bitcode]"
    ++ " [--compile-obj OUT.o] [--link-exe OUT] [--link-bc LINKED.bc] GHC-FLAGS... MODULES...")
  hPutStrLn stderr ("   or: llvm-bitcode-driver --from-bmstg IN.bmstg --target=llvm"
    ++ " [-O0|-O1|-O2] -o OUT.bc [--compile-obj OUT.o] [--link-exe OUT] [--clang-bin CLANG]")
  exitWith (ExitFailure 2)

-- ---------------------------------------------------------------------------
-- * RawCmm stream helpers (drain inside the hook, re-yield downstream)
-- ---------------------------------------------------------------------------

-- | Drain the pipeline stream into a list, keeping its return value.
-- The stream monad is 'UniqDSMT IO' on 9.10+ and plain 'IO' on 9.8
-- (see Note [W223 GHC 9.8/9.14 Compat]); the body is identical for both.
collectGroups :: Stream.Stream PipeM RawCmmGroup a
              -> PipeM ([RawCmmGroup], a)
collectGroups str = go [] (Stream.runStream str)
  where
    go acc (Done r) = return (reverse acc, r)
    go acc (Effect m) = m >>= go acc
    go acc (Yield g k) = go (g : acc) k

-- | Atomically write a file (no torn @.bc@ on interruption).
atomicWriteFile :: FilePath -> BS.ByteString -> IO ()
atomicWriteFile final bs = do
  let tmp = final ++ ".tmp"
  -- Note [W288 stale tmp]: a killed earlier run can leave @final.tmp@
  -- behind; remove it first so the rename below only ever publishes
  -- the bytes written by this run, never a leftover mixture.
  stale <- doesFileExist tmp
  when stale (removeFile tmp)
  BS.writeFile tmp bs
  renameFile tmp final

-- ---------------------------------------------------------------------------
-- * The codegen hook
-- ---------------------------------------------------------------------------

-- | Hook environment, captured once at install time.
--
-- Note [B7 direct set accumulation]: emitted module names file
-- directly into a set (deduplicated and sorted on read) instead of
-- an intermediate list rebuilt into a set at the end; the reported
-- module list is unchanged.
data HookEnv = HookEnv
  { heOutDir :: !FilePath
  , heThin :: !Bool
  , heDump :: !Bool
  , heLayout :: !String
  , heLogger :: !Logger
  , heLlvmCache :: !LlvmConfigCache
  , heEmitted :: !(IORef (Set.Set String))
  , heModules :: !(IORef (Map.Map String LlvmModule))
  }

-- | Query the pinned clang for the data layout of one explicit
-- target triple. The pinned GHC ships no @llvm-targets@ file, so
-- 'GHC.Driver.Config.CmmToLlvm' cannot initialize; the layout is
-- queried once per driver run for the session triple, never for
-- whatever host clang happens to run on (See Note [W277 Pinned
-- Triple/DataLayout] in 'LlvmBitcodeWriter').
clangDataLayout :: FilePath -> String -> IO String
clangDataLayout clang triple = do
  (code, out, err) <- readProcessWithExitCode clang
    ["--target=" ++ triple, "-S", "-emit-llvm", "-o", "-", "-x", "c", "/dev/null"] ""
  case code of
    ExitFailure n ->
      usage ("clang data-layout query failed (exit " ++ show n ++ "): " ++ err)
    ExitSuccess -> case [dl | l <- lines out, Just dl <- [parseDL l]] of
      (dl : _) -> return dl
      [] -> usage ("clang data-layout query found no target datalayout: " ++ out)
  where
    parseDL l = case stripPrefix "target datalayout = \"" l of
      Just rest -> case reverse rest of
        ('"' : revDl) -> Just (reverse revDl)
        _ -> Nothing
      Nothing -> Nothing

-- | Query clang for the session triple's layout and refuse it when
-- it differs from the pinned layout for that triple (See Note
-- [W277 Pinned Triple/DataLayout] in 'LlvmBitcodeWriter'). A pinned
-- clang whose layout drifted must fail closed here, not silently
-- emit bitcode for a different target than the triple names.
requirePinnedLayout :: FilePath -> String -> IO String
requirePinnedLayout clang triple = do
  layout <- clangDataLayout clang triple
  case pinnedDataLayout triple of
    Just pinned
      | layout /= pinned ->
          usage ("clang data-layout mismatch for target " ++ triple
                 ++ ": got " ++ layout ++ ", want pinned " ++ pinned)
      | otherwise -> return layout
    Nothing -> return layout

-- | Build the LLVM codegen configuration from GHC's own defaults
-- ('GHC.Driver.Config.CmmToLlvm.initLlvmCgConfig', which knows every
-- per-compiler field -- including 'llvmCgAvxEnabled' on compilers
-- that carry it -- see Note [W233 job-1655 RCA]) with only portable
-- overrides via record update: the clang-derived data layout for the
-- session triple (mirroring the fabricated @llvm-targets@ file, since
-- the pinned GHC may ship no usable one) and an empty pass table.
-- Every field named here exists on 9.8.4 and 9.14 alike, so no CPP
-- is needed and the AVX slot is inherited untouched per compiler.
mkLlvmCgConfig :: LlvmConfigCache -> Logger -> String -> DynFlags -> IO LlvmCgConfig
mkLlvmCgConfig cache logger layout dflags = do
  base <- initLlvmCgConfig logger cache dflags
  pure base
    { llvmCgPlatform = platform
    , llvmCgContext = initSDocContext dflags PprCode
    , llvmCgFillUndefWithGarbage = gopt Opt_LlvmFillUndefWithGarbage dflags
    , llvmCgSplitSection = gopt Opt_SplitSections dflags
    , llvmCgBmiVersion = case platformArch platform of
        ArchX86_64 -> bmiVersion dflags
        ArchX86 -> bmiVersion dflags
        _ -> Nothing
    , llvmCgLlvmVersion = Nothing
    , llvmCgDoWarn = False
    , llvmCgLlvmTarget = triple
    , llvmCgLlvmConfig = LlvmConfig
        { llvmTargets = [(triple, LlvmTarget layout "" [])]
        , llvmPasses = []
        }
    }
  where
    platform = targetPlatform dflags
    triple = platformMisc_llvmTarget (platformMisc dflags)

-- | Intercept the Cmm-to-raw-Cmm step: run the real lowering, drain the
-- resulting 'RawCmmGroup' stream through 'CmmLlvmToBitcode' into
-- @OUTDIR/<Module>.bc@, then yield an empty 'RawCmmGroup' stream
-- downstream (like @--jstg-only@) so GHC writes valid @.hi@
-- interfaces with zero external @opt@/@llc@ calls (those phases are
-- neutralized by 'neutralizeDownstream'). The module name is recorded
-- as the bitcode source filename so ThinLTO readers register the
-- module in the summary index.
bitcodeHook :: HookEnv
            -> DynFlags
            -> Maybe Module
            -> Stream.Stream PipeM CmmGroupSRTs a
            -> IO (Stream.Stream PipeM RawCmmGroup a)
bitcodeHook he dflags mbMod srtStream = do
  -- Keep the resolved target triple pinned: refuse a malformed triple
  -- here (IO hook) instead of emitting bitcode clang would override,
  -- and refuse a layout that is not the pin for a pinned triple.
  let hookTriple = platformMisc_llvmTarget (platformMisc dflags)
  requireTripleIO hookTriple
  case pinnedDataLayout hookTriple of
    Just pinned
      | heLayout he /= pinned ->
          usage ("data-layout mismatch for target " ++ hookTriple
                 ++ ": got " ++ heLayout he ++ ", want pinned " ++ pinned)
      | otherwise -> return ()
    Nothing -> return ()
  let logger = heLogger he
      profile = targetProfile dflags
      name = maybe "CmmMain" (moduleNameString . moduleName) mbMod
  raw0 <- cmmToRawCmm logger profile srtStream
#if __GLASGOW_HASKELL__ >= 910
  ((groups, r), _dus) <-
    runUDSMT (initDUniqSupply 'B' 0) (collectGroups raw0)
#else
  -- See Note [W223 GHC 9.8/9.14 Compat]: the 9.8 stream already runs
  -- in 'IO', so it drains directly with no supply threading.
  (groups, r) <- collectGroups raw0
#endif
  llvmCfg <- mkLlvmCgConfig (heLlvmCache he) (heLogger he) (heLayout he) dflags
  let replay = Stream.fromList groups >> return r
#if __GLASGOW_HASKELL__ >= 910
  (_r, modul, bs) <-
    cmmStreamToBitcodeThin (heThin he) name logger llvmCfg
      (initDUniqSupply 'L' 0) replay
#else
  -- See Note [W223 GHC 9.8/9.14 Compat]: the 9.8 lowering entry keeps
  -- the 9.14 signature but ignores the supply.
  dusL <- mkSplitUniqSupply 'L'
  (_r, modul, bs) <-
    cmmStreamToBitcodeThin (heThin he) name logger llvmCfg
      dusL replay
#endif
  let bcPath = heOutDir he </> name <.> "bc"
  -- Note [W281 Checked Per-Module Emission]: the Cmm lane's bytes
  -- come from a single 'encodeModule' inside 'cmmStreamToBitcodeThin';
  -- re-encode through the double-encode determinism gate here (as
  -- the --from-bmstg and --link-bc lanes already do) and refuse to
  -- write the file if the two encodings disagree. Multi-CAF modules
  -- (many mutable closure globals plus const rodata) therefore ship
  -- only byte-identical, name-sorted bitcode; the writer-side sort
  -- in 'canonicalModule' is what makes the re-encode agree.
  let bsChecked = encodeModuleChecked modul
  unless (bsChecked == bs) $ liftIO $ do
    hPutStrLn stderr
      ("llvm-bitcode-driver: nondeterministic bitcode encoding for module " ++ name)
    exitWith (ExitFailure 1)
  atomicWriteFile bcPath bsChecked
  atomicModifyIORef' (heEmitted he) (\ms -> (Set.insert name ms, ()))
  -- Note [W280 linked .bc accumulation]: keep the lowered module
  -- itself (not just its name) so --link-bc can merge the whole
  -- compile into one deterministic linked .bc after GHC succeeds;
  -- a module compiled twice replaces its earlier entry.
  atomicModifyIORef' (heModules he) (\ms -> (Map.insert name modul ms, ()))
  case heDump he of
    False -> return ()
    True -> do
      putStrLn ("--bitcode-out: " ++ name ++ " -> " ++ bcPath)
      putStr (bitcodeSummary modul bs)
      -- Flush ordering: keep one module's summary contiguous.
      hPutStrLn stdout ("--bitcode-out: " ++ name ++ " done")
  return (return r)

installBitcodeHook :: LlvmConfigCache -> HookEnv -> G.Ghc ()
installBitcodeHook cache he =
  modifySession $ \e ->
    e { hsc_hooks = (hsc_hooks e)
          { cmmToRawCmmHook = Just (bitcodeHook he)
          , runPhaseHook = Just (PhaseHook (neutralizeDownstream (runPhaseHook (hsc_hooks e))))
          }
      , hsc_llvm_config = cache
      }

-- | Neutralize every downstream object phase so zero external
-- @opt@/@llc@/@as@ processes spawn: the hook already consumed the
-- 'RawCmmGroup' stream into @.bc@ and yields an empty stream, so
-- downstream objects are scratch exhaust. Returning the input path
-- unchanged keeps the pipeline's file threading intact while never
-- invoking a tool. All other phases delegate to the prior hook (or
-- the real 'runPhase' when none was installed).
neutralizeDownstream :: Maybe PhaseHook -> TPhase a -> IO a
neutralizeDownstream prior tp = case tp of
  T_LlvmOpt _ _ f -> return f
  T_LlvmLlc _ _ f -> return f
  T_LlvmMangle _ _ f -> return f
#if __GLASGOW_HASKELL__ >= 910
  T_LlvmAs _ _ _ _ f -> return f
#endif
  T_As _ _ _ _ f -> return f
  T_MergeForeign _ _ f _ -> return f
  _ -> case prior of
    Nothing -> runPhase tp
    Just (PhaseHook h) -> h tp

-- | Write the fabricated LLVM backend configuration the pinned GHC
-- cannot ship (its read-only @libdir@ has no @llvm-targets@ /
-- @llvm-passes@ files, so plain @-fllvm@ fails). The targets entry
-- reuses the clang-queried data layout for the session triple with
-- empty CPU/attribute sets (mirroring 'mkLlvmCgConfig'); the passes
-- table is empty at every level. Downstream objects are scratch
-- exhaust whose @opt@/@llc@ phases are neutralized by
-- 'neutralizeDownstream': only the hook's @.bc@ files are used.
writeLlvmConfig :: FilePath -> String -> String -> IO ()
writeLlvmConfig cfgDir triple layout = do
  createDirectoryIfMissing True cfgDir
  writeFile (cfgDir </> "llvm-targets") (show [(triple, (layout, "", ""))])
  writeFile (cfgDir </> "llvm-passes") (show [(0 :: Int, ""), (1, ""), (2, "")])

-- ---------------------------------------------------------------------------
-- * Post-compile native steps (@--compile-obj@ / @--link-exe@)
-- ---------------------------------------------------------------------------

-- Note [W282 Alias-Shadowed Declarations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Cmm lane spells every closure/CAF definition as an alias
-- (@Lib_caf_closure@ -> @Lib_caf_closure$def@) in its owner module,
-- while importing modules declare the same name as a plain global.
-- 'mergeModules' refuses that alias/global name collision even
-- though the alias definition satisfies the declaration (exactly
-- @llvm-link@ semantics), so a cross-module CAF program could not
-- link at all. Drop body-less/initializer-less declarations whose
-- name any member defines as an alias before merging; genuine
-- definitions keep their names and still refuse loudly in the merge.
dropAliasShadowedDecls :: [LlvmModule] -> [LlvmModule]
dropAliasShadowedDecls ms = map dropDecls ms
  where
    aliasNames = Set.fromList [aliasName a | m <- ms, a <- modAliases m]
    dropDecls m = m
      { modGlobals = filter keepGlob (modGlobals m)
      , modFuncs = filter keepFunc (modFuncs m)
      }
    keepGlob g = globInit g /= Nothing
      || not (Set.member (globName g) aliasNames)
    keepFunc f = funBody f /= Nothing
      || not (Set.member (funName f) aliasNames)

-- | Compile every emitted @.bc@ to a relocatable object with pinned
-- @clang -O2 -Wno-override-module -c@ (plus @-flto=thin@ under
-- @--thinlto@). Objects land in @objDir@, one per module, sorted by
-- module name for determinism. Absolute clang path, so minimal @PATH@
-- is fine.
compileBitcodeObjs :: Opts -> FilePath -> FilePath -> [String] -> IO [FilePath]
compileBitcodeObjs opts outDir objDir names0 = do
  createDirectoryIfMissing True objDir
  -- Note [W276 sorted object order]: sort here, not only at the
  -- call site, so clang/link inputs are name-ordered (bit-identical
  -- link order) even if a caller passes an unsorted module list;
  -- duplicate names stay adjacent and fail at clang as before.
  mapM compileOne (sort names0)
  where
    thinArgs = case optThinLto opts of
      False -> []
      True -> ["-flto=thin"]
    compileOne m = do
      let bc = outDir </> m <.> "bc"
          obj = objDir </> m <.> "o"
      (code, _out, err) <- readProcessWithExitCode (optClangBin opts)
        (["-O2", "-Wno-override-module"] ++ thinArgs ++ ["-c", bc, "-o", obj]) ""
      case code of
        ExitSuccess -> return obj
        ExitFailure n -> do
          hPutStrLn stderr ("llvm-bitcode-driver: clang -c failed for "
            ++ bc ++ " (exit " ++ show n ++ "):\n" ++ err)
          exitWith (ExitFailure 1)

-- | Link objects into a standalone native binary with the pinned GHC
-- RTS driver (@-Wl,-dead_strip@ on Mach-O drops unreachable sections).
linkNativeExe :: Opts -> [FilePath] -> FilePath -> IO ()
linkNativeExe opts objs exe = do
  (code, _out, err) <- readProcessWithExitCode (optGhcBin opts)
    (["-O2"] ++ objs ++ ["-o", exe, "-optl-Wl,-dead_strip"]) ""
  case code of
    ExitSuccess -> return ()
    ExitFailure n -> do
      hPutStrLn stderr ("llvm-bitcode-driver: link failed for "
        ++ exe ++ " (exit " ++ show n ++ "):\n" ++ err)
      exitWith (ExitFailure 1)

-- ---------------------------------------------------------------------------
-- * @--from-bmstg --target=llvm@ mode (W278, see Note [W278 --from-bmstg mode])
-- ---------------------------------------------------------------------------

#if defined(WITH_MSTG_PIPE)
-- | Strict @.bmstg@ header gate (W278): exact 8-byte
-- @BMSTG\\x03\\x00\\x00@ header, mirroring @MstgLlvmDriver@.
bmstgHeader278 :: BS.ByteString
bmstgHeader278 = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00]

die278 :: String -> IO a
die278 msg = do
  hPutStrLn stderr ("llvm-bitcode-driver: " ++ msg)
  exitWith (ExitFailure 1)

either278 :: String -> Either String a -> IO a
either278 _ (Right v) = pure v
either278 what (Left e) = die278 (what ++ ": " ++ e)

-- | W278 mirror of the pipe's @annotateThunkReps@ (pipe Main is not
-- importable): nullary closures lacking type reps take their
-- binder's single rep; primops lacking result reps take
-- 'opResultRep278'. Only the empty-reps case is repaired; unknown
-- families keep empty reps and lowering refuses them fail-closed.
annotateThunkReps278 :: Ast.AstDoc -> Ast.AstDoc
annotateThunkReps278 doc =
  doc {Ast.astItems = map fixItem (Ast.astItems doc)}
  where
    fixItem (Ast.AstBindGroup rec binds) =
      Ast.AstBindGroup rec (map fixBind binds)
    fixItem item = item
    fixBind (Ast.AstBind binder rhs) = Ast.AstBind binder (fixRhs binder rhs)
    fixRhs binder rhs = case rhs of
      Ast.AstClosure upd ccs free args body treps deadEnd ->
        let treps' = case (args, treps) of
              ([], Nothing) -> case Ast.binderReps binder of
                [rep] -> Just [rep]
                _other -> Nothing
              _other -> treps
        in Ast.AstClosure upd ccs free args (fixExpr body) treps' deadEnd
      Ast.AstConRhs kind ident args mf -> Ast.AstConRhs kind ident args mf
    fixExpr expr = case expr of
      Ast.AstApp _ _ -> expr
      Ast.AstLit _ -> expr
      Ast.AstCon _ _ _ -> expr
      Ast.AstOp (Ast.PrimOp name) args [] mid ->
        Ast.AstOp (Ast.PrimOp name) args
          (maybe [] (: []) (opResultRep278 name)) mid
      Ast.AstOp _ _ _ _ -> expr
      Ast.AstCase scr binder altTy alts ->
        Ast.AstCase (fixExpr scr) binder altTy (map fixAlt alts)
      Ast.AstLet rec binds body ->
        Ast.AstLet rec (map fixBind binds) (fixExpr body)
      Ast.AstLetNoEscape rec binds body ->
        Ast.AstLetNoEscape rec (map fixBind binds) (fixExpr body)
      Ast.AstTick tick body -> Ast.AstTick tick (fixExpr body)
    fixAlt (Ast.AstAlt con binders body) =
      Ast.AstAlt con binders (fixExpr body)

-- | Scalar int/word primop result reps (pipe @opResultRep@ table).
opResultRep278 :: String -> Maybe Ast.AstRep
opResultRep278 name
  | name `elem` int64Ops = Just (Ast.AstRep "int64")
  | name `elem` intOps = Just (Ast.AstRep "int")
  | name `elem` word64Ops = Just (Ast.AstRep "word64")
  | name `elem` wordOps = Just (Ast.AstRep "word")
  | otherwise = Nothing
  where
    int64Ops =
      [ "plusInt64#", "subInt64#", "timesInt64#", "quotInt64#"
      , "remInt64#", "negateInt64#", "andInt64#", "orInt64#"
      , "xorInt64#", "notInt64#", "uncheckedIShiftL64#"
      , "uncheckedIShiftRA64#", "uncheckedIShiftRL64#", "eqInt64#"
      , "neInt64#", "gtInt64#", "geInt64#", "ltInt64#", "leInt64#" ]
    intOps =
      [ "+#", "-#", "*#", "quotInt#", "remInt#", "negateInt#"
      , "and#", "or#", "xor#", "not#", "andI#", "orI#", "xorI#"
      , "notI#", "uncheckedIShiftL#", "uncheckedIShiftRA#"
      , "uncheckedIShiftRL#", "eqInt#", "neInt#", "gtInt#", "ltInt#"
      , "leInt#", "==#", "/=#", "<#", "<=#", ">#", ">=#" ]
    word64Ops =
      [ "and64#", "or64#", "xor64#", "not64#", "andWord64#"
      , "orWord64#", "xorWord64#", "notWord64#", "eqWord64#"
      , "neWord64#", "gtWord64#", "geWord64#", "ltWord64#"
      , "leWord64#", "uncheckedShiftL64#", "uncheckedShiftRL64#" ]
    wordOps =
      [ "plusWord#", "minusWord#", "timesWord#", "quotWord#"
      , "remWord#", "uncheckedShiftL#", "uncheckedShiftRL#"
      , "eqWord#", "neWord#", "gtWord#", "geWord#", "ltWord#"
      , "leWord#" ]

-- | Lower one @.bmstg@ document to deterministic @.bc@ via
-- 'lowerDocWithLayoutTarget' + 'encodeModuleChecked'
-- (See Note [W278 Deterministic Re-encode] in 'LlvmBitcodeWriter'),
-- then optionally @clang -c@ to an object and @clang@-link a native
-- executable. All validation (header, thaw, bridge, lowering)
-- completes before any output file is written, so refusals leave
-- no partial @.bc@/@.o@/exe behind. @--target=llvm@ selects the
-- host layout from 'resolveTargetLayout'; any other target, a
-- missing @-o@, or @-o -@ is refused fail-closed.
runFromBmstg :: Opts -> FilePath -> IO ()
runFromBmstg opts src = do
  case optTargetName opts of
    Just "llvm" -> pure ()
    Just t -> usage ("--from-bmstg got --target=" ++ t ++ " (want --target=llvm)")
    Nothing -> usage "--from-bmstg needs --target=llvm"
  unless (optLinkBc opts == Nothing) $
    usage "--link-bc belongs to Cmm mode (see --bitcode-out); --from-bmstg -o already names its single .bc"
  unless (null (optRest opts)) $
    usage ("--from-bmstg takes no GHC flags/modules, got: " ++ unwords (optRest opts))
  outBc <- case optOutputBc opts of
    Just "-" -> usage "--from-bmstg -o - refused (name a .bc file)"
    Just p -> pure p
    Nothing -> usage "--from-bmstg needs -o OUT.bc"
  requireExecutable ("clang", optClangBin opts)
  exists <- doesFileExist src
  unless exists $ die278 ("--from-bmstg input not found: " ++ src)
  raw <- BS.readFile src
  unless (BS.take 8 raw == bmstgHeader278) $
    die278 ("bad .bmstg header in " ++ src ++ " (want BMSTG\\x03\\x00\\x00)")
  mm <- either278 ("MSTG thaw error in " ++ src) (thawAny raw)
  doc0 <- either278 ("MSTG bridge error in " ++ src) (toJstgDoc mm)
  -- Mirror the pipe emit leg: bridged docs omit thunk/primop result
  -- reps and carry dead metadata binds the lowering refuses.
  doc <- case stripDeadMetadataBinds [annotateThunkReps278 doc0] of
    [d] -> pure d
    _ -> die278 "document vanished in metadata strip"
  target <- either278 "target layout" (resolveTargetLayout Nothing)
  modul <- either278 "lowering failed"
    (lowerDocWithLayoutTarget InfoFatSlot Nothing target Map.empty Map.empty doc)
  let bytes = encodeModuleChecked modul
  case optOptLevel opts of
    Just lvl -> hPutStrLn stderr ("llvm-bitcode-driver: -O" ++ show lvl
      ++ " accepted (MSTG optimized upstream; lowering unchanged)")
    Nothing -> pure ()
  createDirectoryIfMissing True (takeDirectory outBc)
  atomicWriteFile outBc bytes
  hPutStrLn stderr ("llvm-bitcode-driver: wrote " ++ outBc
    ++ " [from-bmstg " ++ src ++ ", target=llvm]")
  obj <- case optCompileObj opts of
    Nothing -> pure Nothing
    Just o -> do
      compileBmstgObj opts (fst target) outBc o
      pure (Just o)
  case optLinkExe opts of
    Nothing -> pure ()
    Just exe -> linkBmstgExe opts (fst target) (maybe outBc id obj) exe

compileBmstgObj :: Opts -> String -> FilePath -> FilePath -> IO ()
compileBmstgObj opts triple bc obj = do
  (code, _out, err) <- readProcessWithExitCode (optClangBin opts)
    [clangOptFlag opts, "-Wno-override-module", "--target=" ++ triple, "-c", bc, "-o", obj] ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure n -> die278 ("clang -c failed for " ++ bc
      ++ " (exit " ++ show n ++ "):\n" ++ err)

linkBmstgExe :: Opts -> String -> FilePath -> FilePath -> IO ()
linkBmstgExe opts triple input exe = do
  let flags | os == "darwin" = [clangOptFlag opts, "-Wl,-dead_strip"]
            | otherwise = [clangOptFlag opts, "-ffunction-sections", "-fdata-sections",
                           "-Wl,--gc-sections"]
  (code, _out, err) <- readProcessWithExitCode (optClangBin opts)
    (flags ++ ["--target=" ++ triple, input, "-lm", "-o", exe]) ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure n -> die278 ("clang link failed for " ++ exe
      ++ " (exit " ++ show n ++ "):\n" ++ err)
#else
runFromBmstg :: Opts -> FilePath -> IO ()
runFromBmstg _opts src =
  usage ("--from-bmstg needs a WITH_MSTG_PIPE build"
    ++ " (-DWITH_MSTG_PIPE -inative-hs/mstg -inative-hs/jstg ...); refused " ++ src)
#endif

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  opts <- either usage pure . parseOpts =<< getArgs
  case optFromBmstg opts of
    Just src -> runFromBmstg opts src
    Nothing -> compileViaGhc opts

compileViaGhc :: Opts -> IO ()
compileViaGhc opts = do
  case optOutputBc opts of
    Nothing -> pure ()
    Just _ -> usage "-o OUT.bc belongs to --from-bmstg mode (Cmm mode uses --bitcode-out DIR)"
  outDir <- case optBitcodeOut opts of
    Nothing -> usage "--bitcode-out DIR is required"
    Just d -> pure d
  -- Sanity-check the baked toolchain before compiling anything.
  mapM_ requireExecutable
    [ ("GHC", optGhcBin opts)
    , ("clang", optClangBin opts)
    ]
  createDirectoryIfMissing True outDir
  -- GHC's own objects/interfaces/dumps stay in owned scratch, never
  -- beside the sources or in shared build dirs.
  let scratch = outDir </> "ghc-tmp"
  emitted <- newIORef Set.empty
  lowered <- newIORef Map.empty
  compiled <- G.runGhc (Just (optLibdir opts)) $ do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    -- Force the LLVM backend (@-fllvm@ after caller flags, so it
    -- overrides any caller backend flag): only the LLVM Cmm pipeline
    -- performs proc-point splitting, which the lowering requires.
    -- Downstream @opt@/@llc@ phases are neutralized by
    -- 'neutralizeDownstream' (zero external calls), so @PATH=""@
    -- still succeeds. Force @-no-link@: GHC never links (linking runs
    -- via @--link-exe@); with the empty downstream stream the objects
    -- are scratch exhaust. The hook's 'LlvmCgConfig' is built directly
    -- via 'mkLlvmCgConfig'.
    (df1, files, _warns) <-
      G.parseDynamicFlags (hsc_logger env0) df0
        (map noLoc (optRest opts ++ ["-fllvm", "-no-link"] ++ optLevelFlag opts))
    -- Isolate GHC's own artifacts to owned scratch when the caller did
    -- not pass @-odir@ (never beside sources or in shared build dirs).
    -- Explicit caller @-odir@ is honored as-is.
    let callerOd = "-odir" `elem` optRest opts
        dfIso
          | callerOd = gopt_set df1 Opt_ForceRecomp
          | otherwise = (gopt_set df1 Opt_ForceRecomp)
              { objectDir = Just scratch
              , hiDir = Just scratch
              , hieDir = Just scratch
              , stubDir = Just scratch
              , dumpDir = Just scratch
              }
    _ <- G.setSessionDynFlags dfIso
    df <- G.getSessionDynFlags
    let triple = platformMisc_llvmTarget (platformMisc df)
        cfgDir = outDir </> "llvm-config"
    liftIO (requireTripleIO triple)
    layout <- liftIO (requirePinnedLayout (optClangBin opts) triple)
    liftIO (writeLlvmConfig cfgDir triple layout)
    cache <- liftIO (initLlvmConfigCache cfgDir)
    targets <- mapM (\f -> G.guessTarget (unLoc f) Nothing Nothing) files
    G.setTargets targets
    env <- getSession
    let he = HookEnv
          { heOutDir = outDir
          , heThin = optThinLto opts
          , heDump = optDumpBitcode opts
          , heLayout = layout
          , heLogger = hsc_logger env
          , heLlvmCache = cache
          , heEmitted = emitted
          , heModules = lowered
          }
    installBitcodeHook cache he
#if __GLASGOW_HASKELL__ >= 910
    (depErrs, graph) <- Make.depanalE mkUnknownDiagnostic Nothing [] False
#else
    -- See Note [W223 GHC 9.8/9.14 Compat]: 9.8 'depanalE' takes only
    -- @[ModuleName] -> Bool@.
    (depErrs, graph) <- Make.depanalE [] False
#endif
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets
      mkUnknownDiagnostic Nothing graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    finalGraph <- G.getModuleGraph
    let hscSrc (ms :: ModSummary) = ms_hsc_src ms == HsSrcFile
    pure (res, [ms | ms <- G.mgModSummaries finalGraph, hscSrc ms])
  let (flag, _homeMods) = compiled
  unless (G.succeeded flag) $ do
    hPutStrLn stderr "llvm-bitcode-driver: compilation failed"
    exitWith (ExitFailure 1)
  mods <- Set.toList <$> readIORef emitted
  case mods of
    [] -> do
      hPutStrLn stderr "llvm-bitcode-driver: no modules emitted bitcode; refusing"
      exitWith (ExitFailure 1)
    _ -> pure ()
  hPutStrLn stderr ("llvm-bitcode-driver: wrote "
    ++ show (length mods) ++ " modules: " ++ unwords mods)
  -- Note [W280 --link-bc]: merge every lowered module (name-ordered
  -- via the accumulation map) into one deterministic linked .bc
  -- through the writer's fail-closed merge; a refusal exits before
  -- any linked file is written, and per-module .bc files above are
  -- untouched either way. Note [W282 Sorted Link Input]: sort the
  -- accumulation-map keys explicitly here (not via 'Map.toList'
  -- order) so the merge input order is the sorted module-name order
  -- at this call site, matching 'compileBitcodeObjs'.
  case optLinkBc opts of
    Nothing -> pure ()
    Just linked -> do
      mmap <- readIORef lowered
      -- Note [W288 total sorted link input]: the sorted key list is
      -- walked with a total 'Map.lookup' (never the partial
      -- @Map.!@ operator): keys come from 'mmap' itself, so every
      -- lookup succeeds and the merge input stays name-sorted.
      let orderedMods =
            [m | n <- sort (Map.keys mmap), Just m <- [Map.lookup n mmap]]
      case mergeModules (dropAliasShadowedDecls orderedMods) of
        Left e -> do
          hPutStrLn stderr ("llvm-bitcode-driver: --link-bc merge refused: " ++ e)
          exitWith (ExitFailure 1)
        Right merged -> do
          createDirectoryIfMissing True (takeDirectory linked)
          atomicWriteFile linked (encodeModuleChecked merged)
          hPutStrLn stderr ("llvm-bitcode-driver: wrote linked " ++ linked
            ++ " from " ++ show (Map.size mmap) ++ " modules")
  -- @--compile-obj@ is single-module by construction (one @.bc@ maps to
  -- one @.o@); multi-module programs link via @--link-exe@.
  case optCompileObj opts of
    Just obj -> case mods of
      [m] -> do
        [o] <- compileBitcodeObjs opts outDir (outDir </> "clang-tmp") [m]
        clash <- doesFileExist obj
        case clash of
          True -> usage ("--compile-obj target exists: " ++ obj)
          False -> return ()
        renameFile o obj
      ms -> usage ("--compile-obj needs a single-module program; emitted: "
        ++ unwords ms)
    Nothing -> pure ()
  case optLinkExe opts of
    Just exe -> do
      objs <- compileBitcodeObjs opts outDir (outDir </> "clang-tmp") mods
      linkNativeExe opts objs exe
    Nothing -> pure ()

-- | Fail closed (exit 1) on a malformed resolved target triple
-- (see Note [W275-10c FFI and Nursery Bounds] in 'CmmLlvmToBitcode').
requireTripleIO :: String -> IO ()
requireTripleIO triple = case requireWellFormedTriple triple of
  Right () -> return ()
  Left e -> do
    hPutStrLn stderr ("llvm-bitcode-driver: " ++ e)
    exitWith (ExitFailure 1)

requireExecutable :: (String, FilePath) -> IO ()
requireExecutable (what, path) = do
  ok <- doesFileExist path
  case ok of
    True -> return ()
    False -> usage (what ++ " not found: " ++ path)
