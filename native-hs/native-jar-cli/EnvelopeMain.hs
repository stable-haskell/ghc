-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native finished-module envelope command: one validated fresh
-- @Main.jstg.json@ document plus its compiled source file in, one
-- envelope JSON file out, with NO Java STG lowering. Hello-shaped
-- documents take the exact join; anything else takes the native
-- collection route, which declines outside its scope.
--
-- Each input file is read ONCE through the bounded reader; the
-- document is parsed from those snapshot bytes and both digests
-- are piped to the pinned @sha256sum@ tool over stdin with no
-- second path open (never a self-reported hash), so the carried
-- digests are same-byte proof. Unreadable and oversize inputs
-- refuse, then the 'ModuleEnvelope' producer runs, and @--out@ is
-- written ATOMICALLY (temporary file in the output directory plus
-- rename, never a partial file). Diagnostics go to stderr; stdout
-- carries nothing.
--
-- Exit codes: 0 admitted and written; 1 declined: the document
-- parsed but the producer refused its shape (unsupported shape
-- ONLY — never an invalid document or an IO fault); 2 caller usage
-- errors; 3 any invalid document (the producer found the parsed
-- document self-contradictory: bad digest carriers, tycon or
-- constructor table disagreement, assembly-integrity failure) or
-- any read/hash/parse/write IO failure (unreadable or oversize
-- input, missing digest tool, digest failure, document parse
-- failure, output write failure). @--help@ prints usage on stdout
-- and exits 0.
module Main where

import Control.Exception (IOException, try)
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import ModuleEnvelope
  ( EnvelopeRefusal (..)
  , encodeEnvelope
  , hashInputText
  , produceEnvelopeNative
  , readBoundedFile
  )
import System.Directory (removeFile, renameFile)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory)
import System.IO
  ( hClose
  , hPutStr
  , hPutStrLn
  , hSetEncoding
  , openTempFile
  , stderr
  , stdout
  , utf8
  )

-- | Parsed invocation: the JSTG document, the compiled source file
-- whose bytes the source digest binds, the envelope output, and the
-- pinned @sha256sum@ tool that hashes both inputs (explicit, never
-- PATH search: the install record binds it).
data Config = Config
  { cfgDoc :: FilePath
  , cfgSource :: FilePath
  , cfgOut :: FilePath
  , cfgSha :: FilePath
  }

usage :: String -> String
usage prog =
  "usage: "
    ++ prog
    ++ " --doc Main.jstg.json --source Main.hs --out envelope.json --sha256sum /path/to/sha256sum\n"
    ++ "  Admit the Hello document and write its finished-module envelope.\n"
    ++ "  Each input is read once and hashed from those exact bytes with\n"
    ++ "  the pinned tool over stdin; inputs over 1MiB refuse.\n"
    ++ "  Diagnostics go to stderr; the output file is written\n"
    ++ "  atomically, never partially.\n"
    ++ "  Exit codes: 0 admitted; 1 declined (unsupported shape only);\n"
    ++ "  2 usage; 3 invalid document or read/hash/parse/write failure.\n"

main :: IO ()
main = do
  prog <- getProgName
  args <- getArgs
  if args == ["--help"] || args == ["-h"]
    then do
      hPutStr stdout (usage prog)
      exitWith ExitSuccess
    else case parseArgs args of
      Left why -> do
        hPutStrLn stderr (prog ++ ": " ++ why)
        hPutStr stderr (usage prog)
        exitWith (ExitFailure 2)
      Right cfg -> run prog cfg

-- | Admit, hash, produce and write. An unsupported shape exits 1
-- and writes no output file; an invalid document exits 3, like
-- every IO failure.
run :: String -> Config -> IO ()
run prog cfg = do
  docText <- mustRead "doc" (cfgDoc cfg)
  srcText <- mustRead "source" (cfgSource cfg)
  docHash <- mustHash "doc" (cfgDoc cfg) docText
  srcHash <- mustHash "source" (cfgSource cfg) srcText
  raw <- case parseJson docText of
    Left why -> die 3 (prog ++ ": cannot parse doc input: " ++ why)
    Right value -> pure value
  doc <- case readAstDoc raw of
    Left why -> die 3 (prog ++ ": cannot parse doc input: " ++ why)
    Right parsed -> pure parsed
  env <- case produceEnvelopeNative docHash srcHash raw doc of
    Left (UnsupportedShape why) -> die 1 (prog ++ ": declined: unsupported shape: " ++ why)
    Left (InvalidDocument why) -> die 3 (prog ++ ": declined: invalid document: " ++ why)
    Right admitted -> pure admitted
  mustWrite (cfgOut cfg) (encodeEnvelope env)
  where
    mustRead ctx path = do
      outcome <- readBoundedFile path
      case outcome of
        Left why -> die 3 (prog ++ ": cannot read " ++ ctx ++ " input: " ++ why)
        Right text -> pure text
    mustHash ctx path text = do
      outcome <- hashInputText (cfgSha cfg) text
      case outcome of
        Left why -> die 3 (prog ++ ": cannot hash " ++ ctx ++ " input (" ++ path ++ "): " ++ why)
        Right digest -> pure digest
    mustWrite path text = do
      outcome <- writeAtomic path text
      case outcome of
        Left why -> die 3 (prog ++ ": cannot write output: " ++ why)
        Right () -> pure ()
    die code msg = hPutStrLn stderr msg >> exitWith (ExitFailure code)

-- | Write text to a unique temporary file in the output directory
-- (UTF-8, no trailing newline: the envelope bytes are the file)
-- then rename over the target, so a failure never leaves a partial
-- output. A failed rename removes the temporary file best-effort.
writeAtomic :: FilePath -> String -> IO (Either String ())
writeAtomic path text = do
  tmpOutcome <- try (openTempFile (takeDirectory path) "envelope-")
  case tmpOutcome of
    Left err -> pure (Left ("cannot stage output: " ++ show (err :: IOException)))
    Right (tmpPath, handle) -> do
      bodyOutcome <- try (hSetEncoding handle utf8 >> hPutStr handle text >> hClose handle)
      case bodyOutcome of
        Left err -> do
          _ <- try (removeFile tmpPath) :: IO (Either IOException ())
          pure (Left ("cannot stage output: " ++ show (err :: IOException)))
        Right () -> do
          moveOutcome <- try (renameFile tmpPath path)
          case moveOutcome of
            Left err -> do
              _ <- try (removeFile tmpPath) :: IO (Either IOException ())
              pure (Left ("cannot publish output: " ++ show (err :: IOException)))
            Right () -> pure (Right ())

-- | Parse @--doc DOC --source SRC --out OUT --sha256sum TOOL@: flags
-- in any order, each exactly once, no positionals.
parseArgs :: [String] -> Either String Config
parseArgs argv = go argv Nothing Nothing Nothing Nothing
  where
    go [] (Just doc) (Just src) (Just out) (Just sha) = Right (Config doc src out sha)
    go [] _ _ _ _ = Left "missing required flags (need --doc, --source, --out and --sha256sum)"
    go ("--doc" : value : rest) doc src out sha = case doc of
      Just _ -> Left "duplicate --doc"
      Nothing
        | null value -> Left "--doc needs a nonempty path"
        | otherwise -> go rest (Just value) src out sha
    go ("--source" : value : rest) doc src out sha = case src of
      Just _ -> Left "duplicate --source"
      Nothing
        | null value -> Left "--source needs a nonempty path"
        | otherwise -> go rest doc (Just value) out sha
    go ("--out" : value : rest) doc src out sha = case out of
      Just _ -> Left "duplicate --out"
      Nothing
        | null value -> Left "--out needs a nonempty path"
        | otherwise -> go rest doc src (Just value) sha
    go ("--sha256sum" : value : rest) doc src out sha = case sha of
      Just _ -> Left "duplicate --sha256sum"
      Nothing
        | null value -> Left "--sha256sum needs a nonempty path"
        | otherwise -> go rest doc src out (Just value)
    go ["--doc"] _ _ _ _ = Left "--doc needs exactly 1 value"
    go ["--source"] _ _ _ _ = Left "--source needs exactly 1 value"
    go ["--out"] _ _ _ _ = Left "--out needs exactly 1 value"
    go ["--sha256sum"] _ _ _ _ = Left "--sha256sum needs exactly 1 value"
    go (flag : _) _ _ _ _
      | take 2 flag == "--" = Left ("unknown or incomplete flag: " ++ flag)
      | otherwise = Left ("unexpected positional argument: " ++ flag)
