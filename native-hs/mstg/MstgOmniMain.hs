-- SPDX-License-Identifier: Apache-2.0
-- | @ghc-mstg-omni@: one CLI over every surveyed MSTG native backend.
--
-- Compiles one built-in corpus program ('MstgOmniCorpus', selected with
-- @--entry@) for one or all 'OmniTarget' fan-out targets, with a global
-- @--opt-mstg@ pass selection (0 = lint-only empty pipeline, 6 = full
-- six-pass 'MstgOpt' pipeline run under the per-target 'omniProfile'),
-- and writes each finished image plus a deterministic JSON manifest
-- carrying @SHA-256@ hex digests and byte sizes.
--
-- Per target the pipeline is: 'withCanonicalEntry' (the canonical
-- entry convention from 'MstgOmniAdapters'), the global
-- pre-optimization pass selection under the per-target profile, then
-- genuine emission through the single shared backend leg
-- ('MstgOmniTarget' @emitOmniLeg@) for that target:
--
-- * @jvm-jar@: 'mstgToJvmProgram' (entry name plus baked entry args)
--   then 'jvmAssembleJar' to an executable @.jar@.
-- * @cil-dll@: 'mstgToDll' to a verified PE32+\/CIL @.dll@.
-- * @wasm-gc@: 'compileModule' (entry closure ident) then 'writeWasm'.
-- * @llvm-bc@: 'toJstgDoc' then 'lowerDocWith' (entry name as the @C@
--   entry-point override) then 'encodeModule'.
-- * @darwin-arm64@: 'compileMstgModuleWithEntry' then 'linkReachable'
--   then 'emitMachOWithGot'.
-- * @linux-arm64@: 'compileMstgModuleWithEntry' then 'linkReachable'
--   then 'emitElfWithGot' (@ElfPie@\/@ElfAarch64@).
-- * @linux-x86_64@: 'compileX86ModuleWithEntry' then 'emitX86Elf'.
-- * @linux-rv64@: 'compileRv64ModuleWithEntry' (no second opt pass)
--   then 'emitRv64Elf'.
--
-- File names come from 'omniOutputFileName'; manifest rows (sorted by
-- file name, 'SHA-256' via 'sha256Hex') come from 'manifestEntriesFor'.
-- The on-disk manifest here is JSON (the sibling 'renderOmniManifest'
-- line format is used by the in-memory check matrix instead).
--
-- Pure Haskell: never spawns @clang@, @ld@, @as@, @javac@, @jar@,
-- @wasm-ld@, @python@, @sha256sum@, or any other tool (INV-COMP-006).
-- Every emitter above is a pure in-memory function over the optimized
-- module; the only @IO@ in this CLI is reading flags and writing the
-- emitted bytes and manifest atomically.
--
-- Usage:
--
-- @ghc-mstg-omni --target=\<name|all\> [--target=...] --opt-mstg=0|6
--   --entry=\<name\> (--out-dir=\<dir\> | -o \<file\>) [--manifest-json=\<path\>@
--
-- Space-separated flag forms (@--target all@) are accepted as well.
-- @--list-targets@ prints the known target names, one per line.
module Main (main) where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import Data.Char (ord)
import MstgAst (MstgIdent (..))

import qualified Data.Set as Set
import MstgOmniAdapters (withCanonicalEntry)
import MstgOmniCorpus (OmniProgram (..), omniCorpus, omniProgramNamed)
import MstgOmniTarget
  ( OmniManifestEntry (..)
  , OmniTarget (..)
  , allOmniTargets
  , emitOmniLeg
  , manifestEntriesFor
  , omniOutputFileName
  , omniProfile
  , omniTargetName
  , renderOmniManifestJson
  , sha256Hex
  )
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import System.Directory (createDirectoryIfMissing, removeFile, renameFile)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ options

data Options = Options
  { oTargets :: [String]
  , oOptMstg :: String
  , oEntry :: String
  , oOutDir :: Maybe FilePath
  , oOutput :: Maybe FilePath
  , oManifest :: Maybe FilePath
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options [] "6" "" Nothing Nothing Nothing

-- | Parse @--flag=value@ or @--flag value@ forms, plus @-o file@.
-- Programs come from the built-in corpus, so positional inputs are
-- rejected.
parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions []
  where
    -- See Note [B3 Mstg Omni Perf]: targets accumulate newest-first
    -- and reverse once at the end (was @oTargets opts ++ [val]@ per
    -- flag: O(N^2)).
    go :: Options -> [String] -> [String] -> Either String Options
    go opts rev [] = Right opts {oTargets = reverse rev}
    go _ _ ["-o"] = Left "missing output path after -o"
    go _ _ ["--target"] = Left "missing value after --target"
    go _ _ ["--opt-mstg"] = Left "missing value after --opt-mstg"
    go _ _ ["--entry"] = Left "missing value after --entry"
    go _ _ ["--out-dir"] = Left "missing value after --out-dir"
    go _ _ ["--manifest-json"] = Left "missing value after --manifest-json"
    go opts rev ("-o" : path : rest) = go (opts {oOutput = Just path}) rev rest
    go opts rev ("--target" : val : rest) = go opts (val : rev) rest
    go opts rev ("--opt-mstg" : val : rest) = go (opts {oOptMstg = val}) rev rest
    go opts rev ("--entry" : val : rest) = go (opts {oEntry = val}) rev rest
    go opts rev ("--out-dir" : val : rest) = go (opts {oOutDir = Just val}) rev rest
    go opts rev ("--manifest-json" : val : rest) = go (opts {oManifest = Just val}) rev rest
    go opts rev (flag : rest) = case break (== '=') flag of
      ("--target", '=' : val) -> go opts (val : rev) rest
      ("--opt-mstg", '=' : val) -> go (opts {oOptMstg = val}) rev rest
      ("--entry", '=' : val) -> go (opts {oEntry = val}) rev rest
      ("--out-dir", '=' : val) -> go (opts {oOutDir = Just val}) rev rest
      ("--manifest-json", '=' : val) -> go (opts {oManifest = Just val}) rev rest
      ("--help", _) -> Left usage
      ("-h", _) -> Left usage
      _ | take 2 flag == "--" || (take 1 flag == "-" && flag /= "-") ->
            Left ("unknown flag: " ++ flag)
        | otherwise -> Left ("unexpected positional argument (programs come from the built-in corpus, see --entry): " ++ flag)

usage :: String
usage =
  "usage: ghc-mstg-omni --target=<name|all> [--target=...] --opt-mstg=0|6\n"
    ++ "  --entry=<name> (--out-dir=<dir> | -o <file>) [--manifest-json=<path>]\n"
    ++ "  --list-targets: print target names, one per line\n"
    ++ "defaults: --target=all --opt-mstg=6 --entry=<first corpus program> --out-dir=."

-- | Global pass selection: 0 runs the empty (lint-only) pipeline, 6 the
-- full six-pass pipeline. @all@ is accepted as an alias for 6.
resolveOpt :: String -> Either String Int
resolveOpt val = case val of
  "0" -> Right 0
  "6" -> Right 6
  "all" -> Right 6
  _ -> Left ("unknown --opt-mstg: " ++ val ++ " (want 0|6)")

-- | Match requested names against 'omniTargetName'; @all@ (or no
-- @--target@ flag at all) selects every target. Results follow
-- canonical 'allOmniTargets' order so repeated and reordered flags stay
-- deterministic.
resolveTargets :: [String] -> Either String [OmniTarget]
resolveTargets names
  -- See Note [B3 Mstg Omni Perf]: one 'Set' per side plus single
  -- filters (was @`elem`@\/@`notElem`@ scans per name: O(N*T)).
  | null names || Set.member "all" nameSet = Right allOmniTargets
  | otherwise = case unknown of
      (bad : _) -> Left ("unknown --target: " ++ bad ++ " (want all|" ++ commaList (map omniTargetName allOmniTargets) ++ ")")
      [] -> Right [target | target <- allOmniTargets, Set.member (omniTargetName target) nameSet]
  where
    nameSet = Set.fromList names
    knownSet = Set.fromList (map omniTargetName allOmniTargets)
    unknown = [name | name <- names, Set.notMember name knownSet]

-- | Look up the corpus program; an absent @--entry@ selects the first
-- corpus program. The error lists the known entry names.
resolveEntry :: String -> Either String OmniProgram
resolveEntry name
  | null name = case omniCorpus of
      (prog : _) -> Right prog
      [] -> Left "empty corpus"
  | otherwise = case omniProgramNamed name of
      Just prog -> Right prog
      Nothing ->
        Left ("unknown --entry: " ++ name ++ " (want one of: " ++ commaList (map opName omniCorpus) ++ ")")

-- | Comma-joined list, single 'ShowS' pass.
-- See Note [B3 Mstg Omni Perf].
commaList :: [String] -> String
commaList names = joinNames names ""
  where
    joinNames [] = showString "(none)"
    joinNames [x] = showString x
    joinNames (x : xs) = showString x . showChar ',' . joinNames xs

-- ------------------------------------------------------------ emission

-- | Run the global pass selection: level 0 runs zero passes (lint
-- only), anything else runs the full six-pass pipeline under the
-- per-target profile. Fails closed on lint violations, rendering the
-- offending scopes.
runOpt :: Int -> OmniTarget -> OmniProgram -> Either String OmniProgram
runOpt level target prog =
  case runMstgPipeline (defaultOptEnv (omniProfile target)) passes tagged of
    Right optimized -> Right (prog {opModule = optimized})
    Left errs -> Left ("mstg-opt pipeline failed lint:\n" ++ unlines (map show errs))
  where
    -- See Note [B3 Mstg Omni Perf]: one fused canonical-entry
    -- stamping (was two whole-module traversals composed).
    tagged = withCanonicalEntry target (opModule prog)
    passes = if level == 0 then [] else defaultPipeline

-- | Emit one target's genuine artifact in memory: the single shared
-- backend leg ('emitOmniLeg') over the globally pre-optimized module.
-- The corpus entry name selects the entry binding and the corpus args
-- (always @[]@ for the baked zero-argument @main@) are threaded to
-- the JVM argument-baking leg.
emitFor :: OmniProgram -> OmniTarget -> Either String BS.ByteString
emitFor prog target =
  emitOmniLeg target (miName (opEntry prog)) (opArgs prog) (opModule prog)

-- ------------------------------------------------------------ manifest

-- | Deterministic JSON manifest: fixed key order, rows in the given
-- (file-name sorted) order, LF end. Rendering lives in
-- 'MstgOmniTarget' ('renderOmniManifestJson') so the check suite can
-- verify manifest bytes exactly.
renderManifest :: String -> Int -> [String] -> [OmniManifestEntry] -> String
renderManifest = renderOmniManifestJson

-- ------------------------------------------------------------ driver

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("ghc-mstg-omni: " ++ msg) >> exitFailure

atomicWrite :: FilePath -> BS.ByteString -> IO ()
atomicWrite out bytes = do
  createDirectoryIfMissing True (takeDirectory out)
  let tmp = out ++ ".tmp"
  BS.writeFile tmp bytes
  renamed <- try (renameFile tmp out) :: IO (Either SomeException ())
  case renamed of
    Right () -> return ()
    Left err -> do
      _ <- try (removeFile tmp) :: IO (Either SomeException ())
      failWith ("rename failed for " ++ out ++ ": " ++ show err)

-- | Write the manifest file (text, LF terminated) atomically.
writeManifest :: FilePath -> String -> IO ()
writeManifest path text =
  atomicWrite path (BS.pack (map (fromIntegral . ord) (text ++ "\n")))

-- | Prepare one target's module (canonical entry convention first, so
-- the linting pre-pass validates the wrapper) and emits its genuine
-- artifact bytes.
runTarget :: Int -> FilePath -> OmniProgram -> OmniTarget -> IO (OmniTarget, BS.ByteString)
runTarget level outDir prog target = do
  optProg <- either failWith return (runOpt level target prog)
  bytes <- either failWith return (emitFor optProg target)
  let rel = omniOutputFileName target (opModule optProg)
  atomicWrite (outDir </> rel) bytes
  return (target, bytes)

main :: IO ()
main = do
  args <- getArgs
  if "--list-targets" `elem` args
    then mapM_ putStrLn (map omniTargetName allOmniTargets)
    else do
      opts <- either usageOrFail return (parseArgs args)
      case (oOutDir opts, oOutput opts) of
        (Just _, Just _) -> failWith "use exactly one of --out-dir=<dir> and -o <file>"
        (Nothing, Nothing) -> runOutDir opts "."
        (Just dir, Nothing) -> runOutDir opts dir
        (Nothing, Just out) -> runSingle opts out
  where
    usageOrFail :: String -> IO Options
    usageOrFail msg
      | msg == usage = putStrLn usage >> exitSuccess
      | otherwise = failWith msg

-- | Multi-target mode: one file per target (named by
-- 'omniOutputFileName') plus a JSON manifest.
runOutDir :: Options -> FilePath -> IO ()
runOutDir opts outDir = do
  level <- either failWith return (resolveOpt (oOptMstg opts))
  prog <- either failWith return (resolveEntry (oEntry opts))
  targets <- either failWith return (resolveTargets (oTargets opts))
  if null targets
    then failWith "no targets selected"
    else do
      pairs <- mapM (runTarget level outDir prog) targets
      let entries = manifestEntriesFor (opModule prog) pairs
          manifestPath = case oManifest opts of
            Just path -> path
            Nothing -> outDir </> "manifest.json"
      writeManifest manifestPath (renderManifest (opName prog) level (map omniTargetName targets) entries)
      hPutStrLn stderr ("ghc-mstg-omni: wrote " ++ show (length pairs) ++ " image(s) + " ++ manifestPath)

-- | Single-file mode: exactly one target; the bytes go to @-o@ path and
-- the manifest (only when @--manifest-json@ is given) records that path.
runSingle :: Options -> FilePath -> IO ()
runSingle opts out = do
  level <- either failWith return (resolveOpt (oOptMstg opts))
  prog <- either failWith return (resolveEntry (oEntry opts))
  targets <- either failWith return (resolveTargets (oTargets opts))
  case targets of
    [target] -> do
      optProg <- either failWith return (runOpt level target prog)
      bytes <- either failWith return (emitFor optProg target)
      atomicWrite out bytes
      case oManifest opts of
        Nothing -> hPutStrLn stderr ("ghc-mstg-omni: wrote " ++ out)
        Just manifestPath -> do
          let entry = OmniManifestEntry target out (BS.length bytes) (sha256Hex bytes)
          writeManifest manifestPath (renderManifest (opName prog) level [omniTargetName target] [entry])
          hPutStrLn stderr ("ghc-mstg-omni: wrote " ++ out ++ " + " ++ manifestPath)
    _ -> failWith "-o <file> needs exactly one --target (use --out-dir for --target=all)"

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the omni driver's per-invocation paths with
byte-identical errors, manifests, and artifacts, and zero new flags
(INV-QUAL-006):

* 'parseArgs' accumulates @--target@ values newest-first and
  reverses once (was @oTargets opts ++ [val]@ per flag: O(N^2)).
* 'resolveTargets' builds one 'Set' per side and filters once (was
  @`elem`@\/@`notElem`@ scans per name: O(N*T)).
* 'commaList' is a single right-nested 'ShowS' pass (was a
  left-associated @(++)@ chain).
* 'runOpt' stamps the canonical entry with one fused
  'withCanonicalEntry' pass (was two whole-module traversals
  composed).
* Manifest rendering stays in 'MstgOmniTarget' ('renderOmniManifestJson').
-}
