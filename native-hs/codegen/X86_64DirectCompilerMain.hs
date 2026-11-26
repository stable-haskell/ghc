-- SPDX-License-Identifier: Apache-2.0
-- | @mstg-x86_64-native@: standalone pure-Haskell @MSTG 3.0 \/ JSTG ->
-- direct x86-64 native image@ compiler. Reads @.mstg@, @.bmstg@, and
-- @.jstg@\/@.jstg.json@ inputs (several modules link together), optionally
-- runs the 6-pass 'MstgOpt' pipeline, lowers through 'MstgToX86_64Atoms',
-- and emits a finished @ELF64@ PIE or @PE32+@ image directly: zero @.s@,
-- zero @.o@, zero @as@\/@ld@\/@clang@, zero Python.
module Main (main) where

import qualified Data.ByteString as B
import CodeAtom (ArchABI (..))
import ElfVerifier (ElfGotInfo (..), verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..))
import MstgAst
import MstgBridge (fromJstgDoc)
import MstgCodec (thawBinary, thawText, utf8ToString)
import MstgToX86_64Atoms (CompiledX86 (..), compileX86ModuleWithOpt, x86LinkReachable)
import PeCoffVerifier (verifyPeWithGot)
import PeCoffWriter (PeArch (..), PeKind (..))
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import X86_64ImageEmit (emitX86Elf, emitX86Pe, patchElfGotSlot)
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)

-- ------------------------------------------------------------ options

data Target = TargetLinuxX86 | TargetWinAmd64
  deriving (Eq, Show)

data Options = Options
  { oInputs :: [FilePath]
  , oOptMstg :: Bool
  , oTarget :: Target
  , oEntry :: String
  , oOutput :: Maybe FilePath
  , oHotPatch :: Maybe FilePath
  , oSlot :: Maybe Int
  , oPatchTarget :: Maybe String
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options [] False TargetLinuxX86 "main" Nothing Nothing Nothing Nothing

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = Right opts
    go _ ["-o"] = Left "missing output path after -o"
    go opts ("-o" : path : rest) = go (opts {oOutput = Just path}) rest
    go opts ("--opt-mstg" : rest) = go (opts {oOptMstg = True}) rest
    go opts ("--entry" : name : rest) = go (opts {oEntry = name}) rest
    go opts ("--hot-patch-got" : path : rest) = go (opts {oHotPatch = Just path}) rest
    go opts ("--slot" : n : rest) = case reads n of
      [(v, "")] -> go (opts {oSlot = Just v}) rest
      _ -> Left ("bad --slot value: " ++ n)
    go opts ("--target" : sym : rest) = go (opts {oPatchTarget = Just sym}) rest
    go opts (flag : rest) = case break (== '=') flag of
      ("--arch", '=' : name) -> case name of
        "linux-x86_64" -> go (opts {oTarget = TargetLinuxX86}) rest
        "win-amd64" -> go (opts {oTarget = TargetWinAmd64}) rest
        _ -> Left ("unknown --arch: " ++ name ++ " (want linux-x86_64|win-amd64)")
      _ | take 1 flag == "-" -> Left ("unknown flag: " ++ flag)
        | otherwise -> go (opts {oInputs = oInputs opts ++ [flag]}) rest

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

-- ------------------------------------------------------------ main

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("mstg-x86_64-native: " ++ msg) >> exitFailure

main :: IO ()
main = do
  args <- getArgs
  opts <- either failWith return (parseArgs args)
  case oHotPatch opts of
    Just existing -> runHotPatch opts existing
    Nothing -> runCompile opts

-- | Hot-patch one 8-byte @.got@ slot of an existing ELF64 image. The
-- replacement VMA is resolved from the image's own @.symtab@.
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
  info <- either failWith return (verifyElfWithGot ElfPie ElfX86_64 bs)
  vma <- maybe (failWith ("hot-patch target symbol not in image: " ++ sym)) return (lookup sym (egiSymbolsOf info))
  patched <- either failWith return (patchElfGotSlot bs slot vma)
  B.writeFile out patched
  hPutStrLn stderr ("mstg-x86_64-native: hot-patched slot " ++ show slot ++ " at " ++ sym ++ " -> " ++ out)
  where
    egiSymbolsOf = egiSymbols

runCompile :: Options -> IO ()
runCompile opts = do
  out <- maybe (failWith "needs -o <output>") return (oOutput opts)
  if null (oInputs opts)
    then failWith "needs at least one input module"
    else return ()
  let profile = llvmPhaseBProfile
  mods <- mapM (readInput profile) (oInputs opts)
  mm <- either failWith return (mergeModules mods)
  cn <- either failWith return (compileX86ModuleWithOpt LinuxX86_64 (oOptMstg opts) mm)
  _reach <- either failWith return (x86LinkReachable cn)
  img <- either failWith return (emitFor (oTarget opts) cn)
  either failWith return (verifyFor (oTarget opts) img)
  B.writeFile out img
  setFileMode out 0o755
  hPutStrLn stderr ("mstg-x86_64-native: wrote " ++ out)
  where
    readInput profile path = do
      bs <- B.readFile path
      either failWith return (decodeInput profile path bs)

emitFor :: Target -> CompiledX86 -> Either String B.ByteString
emitFor TargetLinuxX86 cn = emitX86Elf cn
emitFor TargetWinAmd64 cn = emitX86Pe cn

verifyFor :: Target -> B.ByteString -> Either String ()
verifyFor TargetLinuxX86 img = case verifyElfWithGot ElfPie ElfX86_64 img of
  Left err -> Left err
  Right _ -> Right ()
verifyFor TargetWinAmd64 img = case verifyPeWithGot PeAmd64 PeExe img of
  Left err -> Left err
  Right _ -> Right ()
