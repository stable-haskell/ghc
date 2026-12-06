-- SPDX-License-Identifier: Apache-2.0
-- | @linkmeta@: versioned link-metadata CLI.
--
-- Usage: @linkmeta decode FILE.link.json | roundtrip FILE.link.json@.
-- @decode@ validates the manifest and prints its summary; @roundtrip@
-- validates and re-emits canonical bytes on stdout (no trailing
-- newline). Any refusal is reported on stderr with a non-zero exit.
--
-- Intended intake run (from the repository root):
-- @ghc --make -Wall -inative-hs/driver
-- native-hs/driver/Main.hs -o /tmp/linkmeta@
-- then @\/tmp\/linkmeta decode
-- native-hs/driver/fixtures-link-metadata/Main.link.json@.
--
-- Unified-driver handoff (Phase B2): non-linkmeta argv is refused on
-- the usage path below, which additionally reports the unified
-- backend resolution for the same argv through the shared
-- 'UnifiedBackend' registry, so @-fasm@, @-fllvm@, @-fjvm@, @-fclr@,
-- @-fwasmgc@ and their conflicts surface coherently instead of dying
-- as an unknown shape. The @decode@\/@roundtrip@ lanes stay
-- byte-identical.
-- See Note [Unified backend handoff] in 'UnifiedCli'.
module Main where

-- Note [B3 Prune Diag Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The refusal and usage rows chained @(++)@ intermediates per field.
-- The B3 shape renders each row through one 'ShowS' difference-list
-- composition applied once to @""@: byte-identical text, one
-- materialization per row. Decode, summary and round-trip bytes are
-- unchanged.
import LinkMetadata (decodeManifest, encodeManifest, manifestSummary)
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import BundleCliPath (describeLegsSelection)
import UnifiedBackend
  ( backendFlag
  , btObjectFormat
  , describeBackendTarget
  , describeDriverSelection
  , selectBackend
  )

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["decode", path] -> runDecode path
    ["roundtrip", path] -> runRoundtrip path
    _ -> refuseUsage args

-- See Note [Unified backend handoff] in 'UnifiedCli'.
-- See Note [Unified driver end-to-end] in 'UnifiedCli'.
-- | Refuse non-linkmeta argv: the linkmeta usage plus the unified
-- backend resolution for the same argv, so a backend spelling (or a
-- backend conflict) surfaces through the shared registry on the
-- refusal path, followed by the validated execution-plan line for
-- the compile half ('describeDriverSelection': conflicts and
-- capability violations refuse, clean argv names its compile plan).
-- The linkmeta lanes stay byte-identical.
refuseUsage :: [String] -> IO a
refuseUsage args = do
  prog <- getProgName
  hPutStrLn stderr (showString "usage: " . showString prog . showString " decode FILE.link.json | roundtrip FILE.link.json" $ "")
  hPutStrLn stderr (renderBackendSelection args)
  hPutStrLn stderr (describeDriverSelection args)
  mapM_ (hPutStrLn stderr) (describeLegsSelection args)
  exitFailure

-- See Note [Unified backend handoff] in 'UnifiedCli'.
-- | One-line backend resolution for driver diagnostics: the selected
-- leg's flag and object format, the JVM default when argv carries no
-- backend flag, or the canonical conflict diagnostic naming both
-- spellings. Total: no shape throws.
renderBackendSelection :: [String] -> String
renderBackendSelection args = case selectBackend args of
  Left conflict -> conflict
  Right backend ->
    "backend: " ++ backendFlag backend
      ++ " (" ++ btObjectFormat (describeBackendTarget backend) ++ ")"

runDecode :: FilePath -> IO ()
runDecode path = do
  content <- readFile path
  case decodeManifest content of
    Left err -> do
      hPutStrLn stderr (showString path . showString ": refused: " . showString err $ "")
      exitFailure
    Right manifest -> mapM_ putStrLn (manifestSummary manifest)

runRoundtrip :: FilePath -> IO ()
runRoundtrip path = do
  content <- readFile path
  case decodeManifest content of
    Left err -> do
      hPutStrLn stderr (showString path . showString ": refused: " . showString err $ "")
      exitFailure
    Right manifest -> putStr (encodeManifest manifest)
