-- SPDX-License-Identifier: Apache-2.0
-- | @mstg-rv64-native@: standalone pure-Haskell @MSTG 3.0 \/ JSTG ->
-- direct riscv64 native image@ compiler. Reads @.mstg@, @.bmstg@, and
-- @.jstg@\/@.jstg.json@ inputs (several modules link together), optionally
-- runs the 6-pass 'MstgOpt' pipeline, lowers through 'MstgToRv64Atoms',
-- and emits a finished @ELF64@ PIE image directly: zero @.s@, zero @.o@,
-- zero @as@\/@ld@\/@clang@, zero Python, zero subprocesses.
module Main (main) where

-- Note [B3 Arch Elf Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 replaces quadratic list scans in the Arm32\/Rv64\/Ppc64\/
-- S390x\/X86_64 ELF and direct-compiler driver modules with strict
-- indexed structures and single-pass folds, keeping every emitted byte
-- and every refusal diagnostic identical:
--
-- * @(++)@-accumulation becomes difference lists or @Builder@
--   single-pass framing;
-- * @nub@\/@elem@\/per-symbol @lookup@ scans become strict @Map@\/@Set@
--   indexes built once per emission;
-- * repeated section\/reloc traversals become one strict fold producing
--   every accumulator together.
--
-- Determinism is untouched: indexes only accelerate lookups, never
-- reorder output. In this module 'mergeModules' concatenates the four
-- module fields in one @foldr@ pass instead of four 'concatMap'
-- traversals, and 'parseArgs' conses inputs onto a reversed accumulator
-- (reversed once) instead of @(++)@-appending per flag. See Note
-- [B3 Arch Elf Perf].

import qualified Data.ByteString as B
import MstgAst
import MstgBridge (fromJstgDoc)
import MstgCodec (thawBinary, thawText, utf8ToString)
import MstgToRv64Atoms
import Rv64ElfEmit
import Rv64ElfVerifier
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)

-- ------------------------------------------------------------ options

data Options = Options
  { oInputs :: [FilePath]
  , oOptMstg :: Bool
  , oEntry :: String
  , oOutput :: Maybe FilePath
  , oHotPatch :: Maybe FilePath
  , oSlot :: Maybe Int
  , oPatchTarget :: Maybe String
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options [] False "main" Nothing Nothing Nothing Nothing

parseArgs :: [String] -> Either String Options
parseArgs args = case go defaultOptions args of
  -- Inputs are consed in reverse during the scan (See Note
  -- [B3 Arch Elf Perf]); restore CLI order once here.
  Right opts -> Right opts { oInputs = reverse (oInputs opts) }
  Left e -> Left e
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
        "riscv64" -> go opts rest
        _ -> Left ("unknown --arch: " ++ name ++ " (want riscv64)")
      _ | take 1 flag == "-" -> Left ("unknown flag: " ++ flag)
        | otherwise -> go (opts {oInputs = flag : oInputs opts}) rest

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

-- | Link modules field-wise in one @foldr@ pass: each module's four
-- fields are prepended once, replacing four 'concatMap' traversals
-- (See Note [B3 Arch Elf Perf]).
mergeModules :: [MstgModule] -> Either String MstgModule
mergeModules [] = Left "no input modules"
mergeModules mods@(first : _) =
  let (items, dcons, tcons, exts) = foldr combine ([], [], [], []) mods
      combine m (i, d, t, e) =
        (mstgItems m ++ i, mstgDataCons m ++ d, mstgTyCons m ++ t, mstgExternals m ++ e)
  in Right
    ( first
        { mstgItems = items
        , mstgDataCons = dcons
        , mstgTyCons = tcons
        , mstgExternals = exts
        }
    )

-- ------------------------------------------------------------ main

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("mstg-rv64-native: " ++ msg) >> exitFailure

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
  info <- either failWith return (verifyRv64ElfPie bs)
  vma <- maybe (failWith ("hot-patch target symbol not in image: " ++ sym)) return (lookup sym (reiSymbols info))
  patched <- either failWith return (patchRv64GotSlot bs slot vma)
  B.writeFile out patched
  hPutStrLn stderr ("mstg-rv64-native: hot-patched slot " ++ show slot ++ " at " ++ sym ++ " -> " ++ out)

runCompile :: Options -> IO ()
runCompile opts = do
  out <- maybe (failWith "needs -o <output>") return (oOutput opts)
  if null (oInputs opts)
    then failWith "needs at least one input module"
    else return ()
  let profile = llvmPhaseBProfile
  mods <- mapM (readInput profile) (oInputs opts)
  mm <- either failWith return (mergeModules mods)
  cn <- either failWith return (compileRv64ModuleWithEntry LinuxRv64 (oOptMstg opts) (oEntry opts) mm)
  _reach <- either failWith return (rv64LinkReachable cn)
  img <- either failWith return (emitRv64Elf cn)
  either failWith return (verifyOk img)
  B.writeFile out img
  setFileMode out 0o755
  hPutStrLn stderr ("mstg-rv64-native: wrote " ++ out)
  where
    readInput profile path = do
      bs <- B.readFile path
      either failWith return (decodeInput profile path bs)
    verifyOk img = case verifyRv64ElfPie img of
      Left err -> Left err
      Right _ -> Right ()
