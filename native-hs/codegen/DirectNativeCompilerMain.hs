-- SPDX-License-Identifier: Apache-2.0
-- | @mstg-direct-native@: standalone pure-Haskell @MSTG 3.0 \/ JSTG ->
-- direct native image@ compiler. Reads @.mstg@, @.bmstg@, and
-- @.jstg@\/@.jstg.json@ inputs (several modules link together), optionally
-- runs the 6-pass 'MstgOpt' pipeline, lowers through 'MstgToArm64Atoms'
-- with content-addressed caching ('DirectNativeCasStore'), and emits a
-- finished @Mach-O@, @ELF64@ PIE, or @PE32+@ image directly: zero @.S@,
-- zero @.o@, zero @as@\/@ld@\/@clang@, zero Python.
module Main (main) where

import qualified Data.ByteString as B
import CodeAtom (ArchABI (..), CodeAtom (..), atomExports, linkReachable)
import DirectNativeCasStore (CasStats (..), compileWithCas, hotPatchGotFile)
import ElfVerifier (verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElfWithGot)
import GotImageSection (ghcColdTableSymbol, ghcEntryGotSymbol)
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import MachOVerifier (MachOInfo (..), verifyMachOWithGot)
import MachOWriter (emitMachOWithGot)
import MstgToArm64Atoms (CompiledNative (..))
import MstgAst
import MstgBridge (fromJstgDoc)
import MstgCodec (thawBinary, thawText, utf8ToString)
import PeCoffVerifier (verifyPeWithGot)
import PeCoffWriter (PeArch (..), PeKind (..), emitPeWithGot)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): the @win-arm64@
-- loader-private filter below tested every atom export against a
-- two-element list through a per-export closure. 'isLoaderPrivateB3'
-- is the same test as direct O(1) equality with identical filtering:
-- atoms exporting @__ghc_entry_got@ or @__ghc_info_table@ are dropped,
-- everything else is kept in order.
-- See Note [B3 Codegen Atoms Perf].

-- | True for the loader-private symbols the @win-arm64@ image drops.
-- See Note [B3 Codegen Atoms Perf].
isLoaderPrivateB3 :: String -> Bool
isLoaderPrivateB3 e = e == ghcEntryGotSymbol || e == ghcColdTableSymbol

-- ------------------------------------------------------------ options

data Target = TargetDarwin | TargetLinux | TargetWin
  deriving (Eq, Show)

data Options = Options
  { oInputs :: [FilePath]
  , oOptMstg :: Bool
  , oTarget :: Target
  , oCasDir :: FilePath
  , oEntry :: String
  , oOutput :: Maybe FilePath
  , oHotPatch :: Maybe FilePath
  , oSlot :: Maybe Int
  , oPatchTarget :: Maybe String
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions =
  Options [] False TargetDarwin ".cas" "main" Nothing Nothing Nothing Nothing

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = Right opts
    go _ ["-o"] = Left "missing output path after -o"
    go opts ("-o" : path : rest) = go (opts {oOutput = Just path}) rest
    go opts ("--opt-mstg" : rest) = go (opts {oOptMstg = True}) rest
    go opts ("--cas-dir" : dir : rest) = go (opts {oCasDir = dir}) rest
    go opts ("--entry" : name : rest) = go (opts {oEntry = name}) rest
    go opts ("--hot-patch-got" : path : rest) = go (opts {oHotPatch = Just path}) rest
    go opts ("--slot" : n : rest) = case reads n of
      [(v, "")] -> go (opts {oSlot = Just v}) rest
      _ -> Left ("bad --slot value: " ++ n)
    go opts ("--target" : sym : rest) = go (opts {oPatchTarget = Just sym}) rest
    go opts (flag : rest) = case break (== '=') flag of
      ("--arch", '=' : name) -> case name of
        "darwin-arm64" -> go (opts {oTarget = TargetDarwin}) rest
        "linux-arm64" -> go (opts {oTarget = TargetLinux}) rest
        "win-arm64" -> go (opts {oTarget = TargetWin}) rest
        _ -> Left ("unknown --arch: " ++ name ++ " (want darwin-arm64|linux-arm64|win-arm64)")
      _ | take 1 flag == "-" -> Left ("unknown flag: " ++ flag)
      _ -> go (opts {oInputs = oInputs opts ++ [flag]}) rest

-- ------------------------------------------------------------ inputs

decodeInput :: TargetProfile -> FilePath -> B.ByteString -> Either String MstgModule
decodeInput profile path bytes
  | hasSuffix ".bmstg" path = thawBinary bytes
  | hasSuffix ".mstg" path = thawText bytes
  | hasSuffix ".jstg.json" path || hasSuffix ".jstg" path = do
      text <- utf8ToString bytes
      val <- parseJson text
      doc <- readAstDoc val
      fromJstgDoc profile doc
  | otherwise = Left ("unknown input extension: " ++ path ++ " (want .mstg|.bmstg|.jstg|.jstg.json)")
  where
    hasSuffix suffix name = drop (length name - length suffix) name == suffix && length name >= length suffix

mergeModules :: [MstgModule] -> Either String MstgModule
mergeModules [] = Left "no input modules"
mergeModules (first : rest) =
  Right
    ( first
        { mstgItems = concatMap mstgItems (first : rest)
        , mstgDataCons = concatMap mstgDataCons (first : rest)
        , mstgTyCons = concatMap mstgTyCons (first : rest)
        , mstgExternals = concatMap mstgExternals (first : rest)
        }
    )

-- ------------------------------------------------------------ emit

-- | Code-generator ABI per target. @win-arm64@ lowers with the
-- @DarwinArm64@ code generator: 'PeArm64' accepts @DarwinArm64@ atoms
-- only (see 'emitPeWithGot'), so the PE32+ proof is emission plus loader
-- verification over Darwin-convention atoms; live execution remains a
-- Mach-O/ELF matter.
targetArch :: Target -> ArchABI
targetArch TargetDarwin = DarwinArm64
targetArch TargetLinux = LinuxArm64
targetArch TargetWin = DarwinArm64

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("mstg-direct-native: " ++ msg) >> exitFailure

main :: IO ()
main = do
  args <- getArgs
  opts <- either failWith return (parseArgs args)
  case oHotPatch opts of
    Just existing -> runHotPatch opts existing
    Nothing -> runCompile opts

runHotPatch :: Options -> FilePath -> IO ()
runHotPatch opts existing = do
  out <- maybe (failWith "hot-patch mode needs -o <patched>") return (oOutput opts)
  slot <- maybe (failWith "hot-patch mode needs --slot <n>") return (oSlot opts)
  sym <- maybe (failWith "hot-patch mode needs --target <symbol>") return (oPatchTarget opts)
  exists <- doesFileExist existing
  if not exists
    then failWith ("hot-patch input not found: " ++ existing)
    else return ()
  bs <- B.readFile existing
  info <- either failWith return (verifyMachOWithGot bs)
  vma <- maybe (failWith ("hot-patch target symbol not in image: " ++ sym)) return (lookup sym (miSymbols info))
  if out /= existing
    then B.writeFile out bs
    else return ()
  ms <- hotPatchGotFile out slot vma
  case ms of
    Left err -> failWith ("hot-patch failed: " ++ err)
    Right elapsed ->
      hPutStrLn stderr ("mstg-direct-native: hot-patched slot " ++ show slot ++ " at " ++ sym ++ " in " ++ show elapsed ++ " ms -> " ++ out)

runCompile :: Options -> IO ()
runCompile opts = do
  out <- maybe (failWith "needs -o <output>") return (oOutput opts)
  if null (oInputs opts)
    then failWith "needs at least one input module"
    else return ()
  let profile = llvmPhaseBProfile
  mods <- mapM (readInput profile) (oInputs opts)
  mm <- either failWith return (mergeModules mods)
  let arch = targetArch (oTarget opts)
  result <- compileWithCas arch (oCasDir opts) (oOptMstg opts) (oEntry opts) mm
  (cn, stats) <- either failWith return result
  hPutStrLn
    stderr
    ( "mstg-direct-native: cas hits="
        ++ show (csHits stats)
        ++ " misses="
        ++ show (csMisses stats)
        ++ " scc-runs="
        ++ show (csCodegenRuns stats)
    )
  reach <- either failWith return (linkReachable arch (cnStore cn) (cnEntry cn))
  img <- either failWith return (emitFor (oTarget opts) out reach cn)
  either failWith return (verifyFor (oTarget opts) img)
  B.writeFile out img
  setFileMode out 0o755
  hPutStrLn stderr ("mstg-direct-native: wrote " ++ out)
  where
    readInput profile path = do
      bs <- B.readFile path
      either failWith return (decodeInput profile path bs)

-- | Emit the linked image for the requested target. @win-arm64@ lowers with
-- the @DarwinArm64@ code generator ('PeArm64' accepts @DarwinArm64@ atoms
-- only, see 'emitPeWithGot'); the @PE32+@ proof here is emission plus
-- loader verification over Darwin-convention atoms, and live execution is
-- a Mach-O/ELF matter.
emitFor :: Target -> FilePath -> [CodeAtom] -> CompiledNative -> Either String B.ByteString
emitFor TargetDarwin _ reach cn =
  emitMachOWithGot reach (cnEntry cn) "app" (cnColdBytes cn) (cnGotSyms cn)
emitFor TargetLinux _ reach cn =
  emitElfWithGot ElfPie ElfAarch64 reach "main" (cnColdBytes cn) (cnGotSyms cn)
emitFor TargetWin _ reach cn =
  emitPeWithGot PeArm64 PeExe reachPE "_main" [] (cnColdBytes cn) (cnGotSyms cn)
  where
    -- See Note [B3 Codegen Atoms Perf].
    reachPE = filter (not . any isLoaderPrivateB3 . atomExports) reach

-- | Structural verification before anything is written.
verifyFor :: Target -> B.ByteString -> Either String ()
verifyFor TargetDarwin img = case verifyMachOWithGot img of
  Left err -> Left err
  Right _ -> Right ()
verifyFor TargetLinux img = case verifyElfWithGot ElfPie ElfAarch64 img of
  Left err -> Left err
  Right _ -> Right ()
verifyFor TargetWin img = case verifyPeWithGot PeArm64 PeExe img of
  Left err -> Left err
  Right _ -> Right ()
