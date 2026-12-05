-- SPDX-License-Identifier: Apache-2.0
-- | @mstg-multiarch-native@: unified pure-Haskell @MSTG 3.0 \/ JSTG ->
-- direct native image@ cross-compiler for all six targets. Reads @.mstg@,
-- @.bmstg@, and @.jstg@\/@.jstg.json@ inputs (several modules link
-- together), optionally runs the 6-pass 'MstgOpt' pipeline, lowers through
-- the per-ISA code generators with content-addressed caching
-- ('compileWithCasMulti'), and emits finished @Mach-O@, @ELF64@ PIE, or
-- @PE32+@ images directly: zero @.s@, zero @.o@, zero @as@\/@ld@\/@clang@,
-- zero @python@, zero subprocesses.
module Main (main) where

import qualified Data.ByteString as B
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import MstgAst
import MstgBridge (fromJstgDoc)
import MstgCodec (thawBinary, thawText, utf8ToString)
import MultiArchNativeCompiler (TargetImage (..), compileTargetImage)
import MultiArchCasStore (CasStats (..))
import MultiArchTarget
import System.Directory (createDirectoryIfMissing, renameFile)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import Data.Word (Word32)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): 'parseArgs' used
-- to append each input with @(++)@, re-copying the accumulated inputs
-- per flag (O(N^2) over N inputs). Inputs now accumulate by cons in one
-- pass and reverse once at the end, preserving CLI order with no
-- per-flag copy. Diagnostics and defaults are unchanged.
-- See Note [B3 Codegen Atoms Perf].

-- ------------------------------------------------------------ options

data Options = Options
  { oInputs :: [FilePath]
  , oOptMstg :: Bool
  , oTargets :: [MultiTarget]
  , oCasDir :: FilePath
  , oEntry :: String
  , oOutDir :: Maybe FilePath
  , oOutput :: Maybe FilePath
  , oEpochs :: BackendPassEpoch
  }
  deriving (Eq, Show)

defaultOptions :: Options
defaultOptions =
  Options [] False [TgtDarwinArm64] ".cas-multi" "main" Nothing Nothing (BackendPassEpoch 0 0 0)

readEpoch :: String -> Either String Word32
readEpoch s = case reads s of
  [(v, "")] -> Right v
  _ -> Left ("bad epoch value: " ++ s)

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    -- See Note [B3 Codegen Atoms Perf]: single reverse restores order.
    go opts [] = Right opts {oInputs = reverse (oInputs opts)}
    go _ ["-o"] = Left "missing output path after -o"
    go opts ("-o" : path : rest) = go (opts {oOutput = Just path}) rest
    go opts ("--opt-mstg" : rest) = go (opts {oOptMstg = True}) rest
    go opts ("--cas-dir" : dir : rest) = go (opts {oCasDir = dir}) rest
    go opts ("--entry" : name : rest) = go (opts {oEntry = name}) rest
    go opts ("--out-dir" : dir : rest) = go (opts {oOutDir = Just dir}) rest
    go opts ("--epoch-arm64" : n : rest) = case readEpoch n of
      Right v -> go (opts {oEpochs = (oEpochs opts) {epArm64 = v}}) rest
      Left err -> Left err
    go opts ("--epoch-x86_64" : n : rest) = case readEpoch n of
      Right v -> go (opts {oEpochs = (oEpochs opts) {epX86_64 = v}}) rest
      Left err -> Left err
    go opts ("--epoch-rv64" : n : rest) = case readEpoch n of
      Right v -> go (opts {oEpochs = (oEpochs opts) {epRv64 = v}}) rest
      Left err -> Left err
    go opts (flag : rest) = case break (== '=') flag of
      ("--target", '=' : name) -> case parseTargets name of
        Right ts -> go (opts {oTargets = ts}) rest
        Left err -> Left err
      _ | take 1 flag == "-" -> Left ("unknown flag: " ++ flag)
      _ -> go (opts {oInputs = flag : oInputs opts}) rest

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
failWith msg = hPutStrLn stderr ("mstg-multiarch-native: " ++ msg) >> exitFailure

main :: IO ()
main = do
  args <- getArgs
  opts <- either failWith return (parseArgs args)
  case (oOutput opts, oOutDir opts, oTargets opts) of
    (Just _, Just _, _) -> failWith "pass only one of -o <path> and --out-dir <dir>"
    (Just _, _, _ : _ : _) -> failWith "-o takes exactly one --target (use --out-dir for --target=all)"
    (Just _, Nothing, _) -> return ()
    (Nothing, Just _, _) -> return ()
    (Nothing, Nothing, _) -> failWith "needs -o <path> or --out-dir <dir>"
  if null (oInputs opts)
    then failWith "needs at least one input module"
    else return ()
  let profile = llvmPhaseBProfile
  mods <- mapM (readInput profile) (oInputs opts)
  mm <- either failWith return (mergeModules mods)
  mapM_ (buildTarget opts mm) (oTargets opts)
  where
    readInput profile path = do
      bs <- B.readFile path
      either failWith return (decodeInput profile path bs)

-- | Compile, verify, and atomically write one target's image.
buildTarget :: Options -> MstgModule -> MultiTarget -> IO ()
buildTarget opts mm tgt = do
  result <- compileTargetImage tgt (oEpochs opts) (oCasDir opts) (oOptMstg opts) (oEntry opts) mm
  ti <- either failWith return result
  let dest = case oOutput opts of
        Just path -> path
        Nothing -> case oOutDir opts of
          Just dir -> dir </> targetName tgt
          Nothing -> targetName tgt
  case oOutDir opts of
    Just dir -> createDirectoryIfMissing True dir
    Nothing -> return ()
  let tmp = dest ++ ".tmp"
  B.writeFile tmp (tiBytes ti)
  setFileMode tmp 0o755
  renameFile tmp dest
  hPutStrLn
    stderr
    ( "mstg-multiarch-native: wrote " ++ dest ++ " (" ++ targetName tgt ++ ")"
        ++ " cas hits="
        ++ show (csHits (tiStats ti))
        ++ " misses="
        ++ show (csMisses (tiStats ti))
    )
