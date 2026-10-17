-- SPDX-License-Identifier: Apache-2.0
-- | @linkmeta@: versioned link-metadata CLI.
--
-- Usage: @linkmeta decode FILE.link.json | roundtrip FILE.link.json@.
-- @decode@ validates the manifest and prints its summary; @roundtrip@
-- validates and re-emits canonical bytes on stdout (no trailing
-- newline). Any refusal is reported on stderr with a non-zero exit.
--
-- Intended intake run (from the repository root):
-- @ghc --make -Wall -inative-hs/link-metadata
-- native-hs/link-metadata/Main.hs -o /tmp/linkmeta@
-- then @\/tmp\/linkmeta decode
-- native-hs/link-metadata/fixtures/Main.link.json@.
module Main where

import LinkMetadata (decodeManifest, encodeManifest, manifestSummary)
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, putStr, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["decode", path] -> runDecode path
    ["roundtrip", path] -> runRoundtrip path
    _ -> do
      prog <- getProgName
      hPutStrLn stderr ("usage: " ++ prog ++ " decode FILE.link.json | roundtrip FILE.link.json")
      exitFailure

runDecode :: FilePath -> IO ()
runDecode path = do
  content <- readFile path
  case decodeManifest content of
    Left err -> do
      hPutStrLn stderr (path ++ ": refused: " ++ err)
      exitFailure
    Right manifest -> mapM_ putStrLn (manifestSummary manifest)

runRoundtrip :: FilePath -> IO ()
runRoundtrip path = do
  content <- readFile path
  case decodeManifest content of
    Left err -> do
      hPutStrLn stderr (path ++ ": refused: " ++ err)
      exitFailure
    Right manifest -> putStr (encodeManifest manifest)
