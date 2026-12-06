-- SPDX-License-Identifier: Apache-2.0
-- | @ghc-declscc-build@: DeclSCC unit-wide frontend to six real
-- pure-Haskell binary targets.
--
-- Reads one Haskell unit (possibly several @.hs@ files; cross-file
-- cycles form one 'DeclSCC' with zero @.hs-boot@ files), lowers it
-- with 'DeclSccToMstg.compileDeclUnit', and fans out to all six
-- binary targets through the real backend emitters: JVM @.jar@
-- ('MstgToJvmClass'), CIL @.dll@ ('MstgToCilDll'), WasmGC @.wasm@
-- ('MstgToWasmGc'), Mach-O @MH_EXECUTE@ ('MstgToArm64Atoms' plus
-- 'MachOWriter'), ELF64 @EM_X86_64@ ('MstgToX86_64Atoms' plus
-- 'X86_64ImageEmit'), and ELF64 @EM_RISCV@ ('MstgToRv64Atoms' plus
-- 'Rv64ElfEmit'). Zero @.hs-boot@, zero external @clang@\/@javac@\/
-- @python@: every byte is produced by linked-in Haskell code.
--
-- Build (from the worktree root):
--
-- @
-- ghc --make -O1 -Wall -Werror -threaded \\
--   -package base -package bytestring -package containers \\
--   -package directory -package filepath \\
--   -inative-hs\/declscc \\
--   -inative-hs\/mstg -inative-hs\/jstg \\
--   -inative-hs\/mstg -inative-hs\/clr \\
--   -inative-hs\/codegen -inative-hs\/wasmgc \\
--   -inative-hs\/codegen \\
--   -inative-hs\/codegen \\
--   -main-is Main native-hs\/declscc\/DeclSccMultiTargetMain.hs \\
--   -o bin\/ghc-declscc-build
-- @
module Main (main) where

import qualified Data.ByteString as BS
import Control.Exception (onException)
import Data.List (intercalate)
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>), (<.>), takeDirectory)
import System.IO (hClose, hPutStr, openTempFile)
import System.Environment (getArgs)
import System.Exit (die)

import DeclSccTargets
  ( Target (..)
  , allTargets
  , emitTargetBytes
  , parseTarget
  , targetFileExt
  , targetName
  , topNames
  )
import DeclSccToMstg
  ( DeclUnit (..)
  , SccWork (..)
  , compileDeclUnit
  )
import MstgAst (MstgModule (..))

-- ------------------------------------------------------------ options
--
-- Note [Deterministic driver -jN outputs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The driver must emit byte-identical artifacts whether it is asked
-- for @--jobs 1@ or @--jobs 8@ (or the inputs arrive in a different
-- order or from a different workdir): compilation itself is scheduled
-- through 'DeclSccToMstg.compileDeclUnit', whose parallel wave checker
-- merges in canonical task order (See Note [Reproducible -jN Waves]
-- in 'DeclSccReproWaves'), while every backend lane emits through the
-- shared 'DeclSccTargets.emitTargetBytes' pipeline with sorted entries
-- and fixed archive stamps. The target list below joins that contract:
-- an explicit @--target jvm-jar@ must select exactly one emission
-- (never the default plus one more), so the single-target @-o@ file
-- layout and the per-target byte counts are identical no matter how
-- the target was spelled, and repeated flags never double the work.

data Options = Options
  { oEntry :: String
  , oTargets :: [Target]
  , oCasDir :: FilePath
  , oReuseAbi :: Bool
  , oRegenCodegen :: Bool
  , oJobs :: Int
  , oOut :: Maybe FilePath
  , oInputs :: [FilePath]
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options
  { oEntry = "main"
  , oTargets = []
  , oCasDir = ".cas-declscc"
  , oReuseAbi = False
  , oRegenCodegen = False
  , oJobs = 1
  , oOut = Nothing
  , oInputs = []
  }

usage :: String
usage = unlines
  [ "ghc-declscc-build: DeclSCC unit frontend to six binary targets"
  , "usage: ghc-declscc-build --entry <name> --target <t> [--cas-dir <dir>]"
  , "         [--reuse-abi] [--regen-codegen] [--jobs N] -o <out> <inputs...>"
  , "  --entry <name>   exported closure to use as the program entry (default: main)"
  , "  --target <t>     jvm-jar|cil-dll|wasmgc|darwin-arm64|linux-x86_64|linux-rv64|all"
  , "                   (repeatable; default: jvm-jar)"
  , "  --cas-dir <dir>  content-address cache directory (default: .cas-declscc)"
  , "  --reuse-abi      reuse cached target bytes when per-SCC H_sem/H_mstg match"
  , "  --regen-codegen  ignore the cache, re-emit every target, refresh the cache"
  , "  --jobs N         frontend worker count, passed to compileDeclUnit (default: 1)"
  , "  -o <out>         single target: output file; --target all: output directory"
  ]

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    -- No explicit @--target@ means the default @jvm-jar@ lane; explicit
    -- repeats append, so de-duplicate here (order-preserving) to keep
    -- one emission per target and the single-target @-o@ file layout.
    -- See Note [Deterministic driver -jN outputs].
    -- See Note [B3 Driver Args Perf].
    --
    -- Note [B3 Driver Args Perf]
    -- Flag and target lists used to grow with @xs ++ [x]@ per flag
    -- (O(F^2) copies) and de-duplicated with 'nub' (O(T^2)). The
    -- accumulator below conses (O(1) per flag) and reverses once at
    -- the end; 'ordNubTargets' keeps first-occurrence order exactly
    -- like the old 'nub', so emission order and the single-target
    -- @-o@ layout are byte-identical.
    go opts [] = Right opts
      { oTargets = case ordNubTargets (reverse (oTargets opts)) of
          [] -> [TJvmJar]
          unique -> unique
      , oInputs = reverse (oInputs opts)
      }
    ordNubTargets = goTargets Set.empty
      where
        goTargets _ [] = []
        goTargets seen (t : ts)
          | t `Set.member` seen = goTargets seen ts
          | otherwise = t : goTargets (Set.insert t seen) ts
    go _ ["-o"] = Left "missing output path after -o"
    go opts ("-o" : path : rest) = go (opts {oOut = Just path}) rest
    go opts ("--entry" : name : rest) = go (opts {oEntry = name}) rest
    go opts ("--cas-dir" : dir : rest) = go (opts {oCasDir = dir}) rest
    go opts ("--jobs" : n : rest) = case reads n of
      [(k, "")] | k >= 1 -> go (opts {oJobs = k}) rest
      _ -> Left ("bad --jobs value: " ++ n ++ " (want a positive integer)")
    go opts ("--reuse-abi" : rest) = go (opts {oReuseAbi = True}) rest
    go opts ("--regen-codegen" : rest) = go (opts {oRegenCodegen = True}) rest
    go opts ("--target" : name : rest)
      | name == "all" = go (opts {oTargets = reverse allTargets}) rest
      | otherwise = case parseTarget name of
          Right t -> go (opts {oTargets = t : oTargets opts}) rest
          Left err -> Left err
    go opts (flag : rest) = case break (== '=') flag of
      ("--target", '=' : name)
        | name == "all" -> go (opts {oTargets = reverse allTargets}) rest
        | otherwise -> case parseTarget name of
            Right t -> go (opts {oTargets = t : oTargets opts}) rest
            Left err -> Left err
      ("--entry", '=' : name) -> go (opts {oEntry = name}) rest
      ("--cas-dir", '=' : dir) -> go (opts {oCasDir = dir}) rest
      ("--jobs", '=' : n) -> case go opts ["--jobs", n] of
        Right optsNext -> go optsNext rest
        Left err -> Left err
      _ | take 1 flag == "-" -> Left ("unknown flag: " ++ flag ++ "\n" ++ usage)
        | otherwise -> go (opts {oInputs = flag : oInputs opts}) rest

-- ------------------------------------------------------------ CAS

-- | Shared real emission ('DeclSccTargets.emitTargetBytes'): the CLI and
-- the end-to-end check lower through the identical backend pipeline.
emitTarget :: Target -> String -> MstgModule -> Either String BS.ByteString
emitTarget = emitTargetBytes

-- | Content fingerprint: entry plus every per-SCC H_sem\/H_mstg hash.
fingerprint :: String -> Target -> DeclUnit -> String
fingerprint entry target unit = unlines
  ( ("entry=" ++ entry)
  : ("target=" ++ targetName target)
  : [ swKey w ++ " " ++ swHsem w ++ " " ++ swHmstg w | w <- duSccWork unit ]
  )

casKeyPath :: FilePath -> Target -> FilePath
casKeyPath dir target = dir </> targetName target <.> "key"

casBinPath :: FilePath -> Target -> FilePath
casBinPath dir target = dir </> targetName target <.> "bin"

-- Note [Atomic warm CAS writes for concurrent ghcd -jN sharing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One warm @--cas-dir@ is shared by every concurrent @ghcd -j8@
-- worker compiling the same project: plain @writeFile@ truncates the
-- destination first, so a sibling reader can observe a torn prefix and
-- seal artifact bytes that match neither the cold @-j1@ build nor any
-- other schedule, while a fixed @.tmp@ name shared across processes
-- lets one writer truncate (or consume via rename) a sibling's
-- in-flight temporary and corrupt or crash the install. The atomic
-- installers below therefore create an exclusively-held unique
-- temporary ('openTempFile', same directory so the rename stays on
-- one filesystem) and rename it over the destination instead, so
-- readers only ever observe whole files and concurrent writers never
-- share a temporary. Same-fingerprint concurrent writes
-- carry byte-identical payloads (the fingerprint covers entry,
-- target, and every per-SCC @H_sem@\/@H_mstg@, and emission is a pure
-- function of those), so last-writer-wins is benign, and the binary
-- lands before the key: a reader that observes the new key is then
-- guaranteed the matching binary is already installed. A failed
-- install removes its own unique temporary, leaving no litter behind.
--
-- Cross-project sharing of one @--cas-dir@ is out of scope: distinct
-- fingerprints address the same per-target slot, and a reader that
-- observes a foreign key fails the equality check and re-emits
-- (fail-closed self-heal), never silently reusing foreign bytes for
-- its own fingerprint.

-- | Atomically install one text cache file. See Note [Atomic warm CAS
-- writes for concurrent ghcd -jN sharing].
atomicWriteFile :: FilePath -> String -> IO ()
atomicWriteFile path content = do
  (tmp, h) <- openTempFile (takeDirectory path) ".declscc-tmp"
  (hPutStr h content >> hClose h >> renameFile tmp path)
    `onException` removeFile tmp

-- | Atomically install one binary cache file. See Note [Atomic warm
-- CAS writes for concurrent ghcd -jN sharing].
atomicWriteBytes :: FilePath -> BS.ByteString -> IO ()
atomicWriteBytes path content = do
  (tmp, h) <- openTempFile (takeDirectory path) ".declscc-tmp"
  (BS.hPut h content >> hClose h >> renameFile tmp path)
    `onException` removeFile tmp

-- | Emit one target, reusing cached bytes when '--reuse-abi' holds and
-- the fingerprint matches. Returns the bytes plus a cache-note.
buildOne
  :: Options -> DeclUnit -> MstgModule -> Target
  -> IO (Either String (BS.ByteString, String))
buildOne opts unit mm target = do
  let key = fingerprint (oEntry opts) target unit
      kp = casKeyPath (oCasDir opts) target
      bp = casBinPath (oCasDir opts) target
  cached <-
    if oReuseAbi opts && not (oRegenCodegen opts)
      then do
        keyHit <- doesFileExist kp
        binHit <- doesFileExist bp
        if keyHit && binHit
          then do
            old <- readFile kp
            if old == key then fmap Just (BS.readFile bp) else return Nothing
          else return Nothing
      else return Nothing
  case cached of
    Just bs -> return (Right (bs, "reused-cas"))
    Nothing -> case emitTarget target (oEntry opts) mm of
      Left err -> return (Left err)
      Right bs -> do
        -- Atomic installs, binary before key: concurrent sharers of
        -- one warm --cas-dir never observe torn prefixes.
        -- See Note [Atomic warm CAS writes for concurrent ghcd -jN sharing].
        atomicWriteBytes bp bs
        atomicWriteFile kp key
        return (Right (bs, "emitted"))

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  argv <- getArgs
  opts <- case parseArgs argv of
    Left err -> die err
    Right opts -> return opts
  out <- case oOut opts of
    Nothing -> die ("missing -o <out>\n" ++ usage)
    Just path -> return path
  if null (oInputs opts)
    then die ("no input files\n" ++ usage)
    else return ()
  if null (oEntry opts)
    then die "empty --entry name"
    else return ()
  files <- mapM (\path -> fmap ((,) path) (readFile path)) (oInputs opts)
  unit <- compileDeclUnit (oJobs opts) files >>= \caseResult ->
    case caseResult of
      Left err -> die ("declscc: " ++ err)
      Right unit -> return unit
  let mm = duModule unit
  if oEntry opts `elem` topNames mm
    then return ()
    else die ("declscc: unknown entry: " ++ oEntry opts
      ++ " (top-level: " ++ intercalate ", " (topNames mm) ++ ")")
  createDirectoryIfMissing True (oCasDir opts)
  let multi = length (oTargets opts) > 1
  if multi then createDirectoryIfMissing True out else return ()
  results <- mapM (buildOne opts unit mm) (oTargets opts)
  case sequence results of
    Left err -> die ("declscc: " ++ err)
    Right outputs -> mapM_ (writeOne out multi (oEntry opts)) (zip (oTargets opts) outputs)
  where
    writeOne :: FilePath -> Bool -> String -> (Target, (BS.ByteString, String)) -> IO ()
    writeOne out multi entry (target, (bs, note)) = do
      let path
            | multi = out </> (entry ++ "-" ++ targetName target <.> targetFileExt target)
            | otherwise = out
      BS.writeFile path bs
      putStrLn (targetName target ++ ": " ++ show (BS.length bs)
        ++ " bytes " ++ note ++ " -> " ++ path)
