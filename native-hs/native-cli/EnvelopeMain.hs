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
module Main (main) where

import Control.Exception (IOException, try)
import qualified Data.Set as Set
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import ModuleEnvelope
  ( EnvelopeRefusal (..)
  , encodeEnvelope
  , encodeLibraryEnvelope
  , hashInputText
  , produceEnvelopeNative
  , produceHelperEnvelope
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

-- | One producer triple: the JSTG document, the compiled source file
-- whose bytes the source digest binds, and the envelope output the
-- triple writes.
data Triple = Triple
  { tDoc :: FilePath
  , tSource :: FilePath
  , tOut :: FilePath
  }

-- | Parsed invocation: repeatable triples in command order, the one
-- @--entry-doc@ designating the entry triple, and the pinned
-- @sha256sum@ tool that hashes every input (explicit, never PATH
-- search: the install record binds it).
data Config = Config
  { cfgTriples :: [Triple]
  , cfgEntryDoc :: Maybe FilePath
  , cfgSha :: FilePath
  }

usage :: String -> String
usage prog =
  "usage: "
    ++ prog
    ++ " --doc Main.jstg.json --source Main.hs --out envelope.json --sha256sum /path/to/sha256sum [--entry-doc Main.jstg.json]\n"
    ++ "  Admit the Hello document and write its finished-module envelope.\n"
    ++ "  Triple flags (--doc, --source, --out) repeat and zip in order;\n"
    ++ "  one --entry-doc names the entry triple. A lone triple without\n"
    ++ "  --entry-doc keeps the legacy single-producer invocation.\n"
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

-- | Dispatch one invocation: a lone triple without @--entry-doc@
-- keeps the legacy single-producer invocation byte-identical; an
-- entry triple plus helpers runs every triple and publishes every
-- output only when all admit. More than one triple without an entry
-- designation refuses instead of guessing the entry.
run :: String -> Config -> IO ()
run prog cfg = case (cfgEntryDoc cfg, cfgTriples cfg) of
  (Nothing, [triple]) -> runSingle prog (cfgSha cfg) triple
  (Nothing, _) -> do
    hPutStrLn stderr (prog ++ ": multiple triples need --entry-doc naming the entry triple")
    hPutStr stderr (usage prog)
    exitWith (ExitFailure 2)
  (Just entryDoc, triples) -> runMulti prog cfg entryDoc triples

-- | Admit, hash, produce and write. An unsupported shape exits 1
-- and writes no output file; an invalid document exits 3, like
-- every IO failure.
runSingle :: String -> FilePath -> Triple -> IO ()
runSingle prog sha triple = do
  docText <- mustRead "doc" (tDoc triple)
  srcText <- mustRead "source" (tSource triple)
  docHash <- mustHash "doc" (tDoc triple) docText
  srcHash <- mustHash "source" (tSource triple) srcText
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
  mustWrite (tOut triple) (encodeEnvelope env)
  where
    mustRead ctx path = do
      outcome <- readBoundedFile path
      case outcome of
        Left why -> die 3 (prog ++ ": cannot read " ++ ctx ++ " input: " ++ why)
        Right text -> pure text
    mustHash ctx path text = do
      outcome <- hashInputText sha text
      case outcome of
        Left why -> die 3 (prog ++ ": cannot hash " ++ ctx ++ " input (" ++ path ++ "): " ++ why)
        Right digest -> pure digest
    mustWrite path text = do
      outcome <- writeAtomic path text
      case outcome of
        Left why -> die 3 (prog ++ ": cannot write output: " ++ why)
        Right () -> pure ()
    die code msg = hPutStrLn stderr msg >> exitWith (ExitFailure code)

-- | Produce every triple before publishing any output, so a declined
-- or failed triple publishes nothing. The entry triple takes the
-- entry route (Hello allowed, entry required as today); every other
-- triple takes the helper route (collection forced, entryless).
runMulti :: String -> Config -> FilePath -> [Triple] -> IO ()
runMulti prog cfg entryDoc triples = do
  produced <- mapM (produceTriple prog cfg entryDoc) triples
  mapM_ mustWrite produced
  where
    mustWrite (path, text) = do
      outcome <- writeAtomic path text
      case outcome of
        Left why -> die 3 (prog ++ ": cannot write output: " ++ why)
        Right () -> pure ()
    die code msg = hPutStrLn stderr msg >> exitWith (ExitFailure code)

-- | Admit, hash and produce one triple. The entry triple routes like
-- the legacy invocation; helper triples route through the entryless
-- helper producer, which declines exact-join helpers as out-of-scope
-- (never a forged entry) and entry-carrying helpers as
-- multiple-entry.
produceTriple :: String -> Config -> FilePath -> Triple -> IO (FilePath, String)
produceTriple prog cfg entryDoc triple = do
  docText <- mustRead "doc" (tDoc triple)
  srcText <- mustRead "source" (tSource triple)
  docHash <- mustHash "doc" (tDoc triple) docText
  srcHash <- mustHash "source" (tSource triple) srcText
  raw <- case parseJson docText of
    Left why -> die 3 (prog ++ ": cannot parse doc input: " ++ why)
    Right value -> pure value
  doc <- case readAstDoc raw of
    Left why -> die 3 (prog ++ ": cannot parse doc input: " ++ why)
    Right parsed -> pure parsed
  if tDoc triple == entryDoc
    then do
      env <- case produceEnvelopeNative docHash srcHash raw doc of
        Left (UnsupportedShape why) -> die 1 (declined why)
        Left (InvalidDocument why) -> die 3 (prog ++ ": declined: " ++ tDoc triple ++ ": invalid document: " ++ why)
        Right admitted -> pure admitted
      pure (tOut triple, encodeEnvelope env)
    else do
      lib <- case produceHelperEnvelope docHash srcHash raw doc of
        Left (UnsupportedShape why) -> die 1 (declined why)
        Left (InvalidDocument why) -> die 3 (prog ++ ": declined: " ++ tDoc triple ++ ": invalid document: " ++ why)
        Right admitted -> pure admitted
      pure (tOut triple, encodeLibraryEnvelope lib)
  where
    declined why = prog ++ ": declined: " ++ tDoc triple ++ ": unsupported shape: " ++ why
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

-- | Parse repeatable @--doc DOC --source SRC --out OUT@ triples with
-- one @--entry-doc DOC@ naming the entry triple and exactly one
-- @--sha256sum TOOL@: flags in any order, no positionals. Triple
-- values zip in command order; a lone triple without @--entry-doc@
-- is the legacy single-producer invocation. @--doc@ and @--out@
-- values must not repeat: the same document staged twice must not
-- take both the entry and helper routes, and two triples must not
-- share one output.
--
-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Duplicate detection below is one 'Set' insertion pass per list
-- ('hasDups'): the old @nub xs \/= xs@ spelling compared every pair
-- of paths (quadratic in the triple count). Verdicts and messages
-- are unchanged.
--
-- | Linear duplicate probe: exactly the old @nub@ verdict, decided
-- by one set-insertion pass instead of pairwise comparison.
hasDups :: [FilePath] -> Bool
hasDups paths = Set.size (Set.fromList paths) /= length paths
parseArgs :: [String] -> Either String Config
parseArgs argv = go argv [] [] [] [] []
  where
    go [] docs sources outs entries shas = do
      sha <- case shas of
        [tool] -> Right tool
        [] -> Left "missing required flags (need --doc, --source, --out and --sha256sum)"
        _ -> Left "duplicate --sha256sum"
      entry <- case entries of
        [] -> Right Nothing
        [doc] -> Right (Just doc)
        _ -> Left "duplicate --entry-doc"
      triples <- zipTriples (reverse docs) (reverse sources) (reverse outs)
      case entry of
        Just doc
          | not (any ((== doc) . tDoc) triples) ->
              Left ("--entry-doc does not match any --doc triple: " ++ doc)
        _ -> Right (Config triples entry sha)
    go ("--doc" : value : rest) docs sources outs entries shas
      | null value = Left "--doc needs a nonempty path"
      | otherwise = go rest (value : docs) sources outs entries shas
    go ("--source" : value : rest) docs sources outs entries shas
      | null value = Left "--source needs a nonempty path"
      | otherwise = go rest docs (value : sources) outs entries shas
    go ("--out" : value : rest) docs sources outs entries shas
      | null value = Left "--out needs a nonempty path"
      | otherwise = go rest docs sources (value : outs) entries shas
    go ("--entry-doc" : value : rest) docs sources outs entries shas
      | null value = Left "--entry-doc needs a nonempty path"
      | otherwise = go rest docs sources outs (value : entries) shas
    go ("--sha256sum" : value : rest) docs sources outs entries shas
      | null value = Left "--sha256sum needs a nonempty path"
      | otherwise = go rest docs sources outs entries (value : shas)
    go ["--doc"] _ _ _ _ _ = Left "--doc needs exactly 1 value"
    go ["--source"] _ _ _ _ _ = Left "--source needs exactly 1 value"
    go ["--out"] _ _ _ _ _ = Left "--out needs exactly 1 value"
    go ["--entry-doc"] _ _ _ _ _ = Left "--entry-doc needs exactly 1 value"
    go ["--sha256sum"] _ _ _ _ _ = Left "--sha256sum needs exactly 1 value"
    go (flag : _) _ _ _ _ _
      | take 2 flag == "--" = Left ("unknown or incomplete flag: " ++ flag)
      | otherwise = Left ("unexpected positional argument: " ++ flag)

-- | Zip collected triple values in command order. Counts must agree
-- with at least one complete triple.
zipTriples :: [FilePath] -> [FilePath] -> [FilePath] -> Either String [Triple]
zipTriples docs sources outs
  | null docs = Left "missing required flags (need --doc, --source, --out and --sha256sum)"
  | not (length docs == length sources && length sources == length outs) =
      Left "mismatched triple flags (need equal numbers of --doc, --source and --out)"
  | hasDups docs = Left "duplicate --doc"
  | hasDups outs = Left "duplicate --out"
  | otherwise = Right (zipWith3 Triple docs sources outs)
