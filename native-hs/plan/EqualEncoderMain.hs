-- SPDX-License-Identifier: Apache-2.0
-- | Equality-focused helper CLI (not an installed driver): equal-plan-encode DOC --worker UNIT MODULE NAME NS
-- --source SRC --doc-sha256 HEX --source-sha256 HEX
-- --method-owner OWNER --method-name NAME.
--
-- Reads the pinned JSTG document DOC (and the compiled source file SRC),
-- admits the unique top-level binding with the exact qualified worker
-- identity through 'EqualProject.projectEqualWorker', lowers the projected
-- spec ('PlanLower.lowerEqualWorker', which re-validates), and prints the
-- EXACT canonical plan JSON bytes to stdout with NO trailing newline.
-- All diagnostics, refusals, and usage go to stderr.
-- Canonical/schema/header/semantic validation and raw byte/depth limits are
-- caller prerequisites; this helper is the focused projection endpoint only.
-- It does not prove these prerequisites or verify the supplied hashes itself.
--
-- @doc_sha256@/@source_sha256@ are REQUIRED explicit producer
-- assertions: the hex of the input JSTG document bytes and of the
-- compiled source file bytes, computed by established providers
-- (the reference driver's hashlib digest, cross-checked against
-- the compiler's own doc-byte digest) and carried here, never
-- computed in Haskell. They are assertions, not independently
-- verified proof; downstream selection re-checks the doc digest
-- against the exact input bytes, and every other binding still
-- refuses loudly. This module owns no cryptographic code.
--
-- Word banks are FIXED by the production contract: result @w[0]@
-- with the two formals on banks 0 and 1 (@Codegen@ @wi=0@). There
-- is deliberately no bank-override flag: an arbitrary override is
-- not admissible as admission proof.
--
-- Exit codes: 0 emitted; 1 anything else (usage, unreadable input,
-- unparsable JSON, selection/admission/projection/lowering refusal).
-- The plan JSON on stdout is the ONLY success output.
module Main where

import Control.Exception (bracket)
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import EqualProject (projectEqualWorker)
import PlanLower (lowerEqualWorker)
import PlanModel (encodePlan)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.IO (IOMode (..), hClose, hGetContents, hPutStrLn, hSetEncoding, openFile, stderr, utf8)
import System.IO.Error (catchIOError)

data Config = Config
  { cfgDoc :: FilePath
  , cfgUnit :: String
  , cfgModule :: String
  , cfgName :: String
  , cfgNs :: String
  , cfgSource :: FilePath
  , cfgDocSha :: String
  , cfgSrcSha :: String
  , cfgOwner :: String
  , cfgMethod :: String
  }

data Flags = Flags
  { fUnit :: Maybe String
  , fModule :: Maybe String
  , fName :: Maybe String
  , fNs :: Maybe String
  , fSource :: Maybe FilePath
  , fDocSha :: Maybe String
  , fSrcSha :: Maybe String
  , fOwner :: Maybe String
  , fMethod :: Maybe String
  }

emptyFlags :: Flags
emptyFlags = Flags Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

usage :: String
usage =
  "usage: equal-plan-encode DOC --worker UNIT MODULE NAME NS --source SRC\n"
    ++ "                  --doc-sha256 HEX --source-sha256 HEX\n"
    ++ "                  --method-owner OWNER --method-name NAME\n"
    ++ "  DOC is a pinned JSTG document; SRC is the compiled source file.\n"
    ++ "  The sha flags are explicit producer assertions (64 hex each).\n"
    ++ "  Emits canonical plan JSON on stdout (no trailing newline), rc 0;\n"
    ++ "  any refusal or error reports on stderr with rc 1."

main :: IO ()
main = do
  prog <- getProgName
  args <- getArgs
  case parseArgs args of
    Left why -> do
      hPutStrLn stderr (prog ++ ": " ++ why)
      hPutStrLn stderr usage
      exitWith (ExitFailure 1)
    Right cfg -> run prog cfg

-- | Gate-first project, lower, and exact-JSON emit (shared by every
-- invocation: there is no test-only short-name mode here, and no
-- bank override: production banks are fixed 0\/1).
run :: String -> Config -> IO ()
run prog cfg = do
  docBytes <- readBytes prog (cfgDoc cfg)
  _ <- readBytes prog (cfgSource cfg)
  docVal <-
    case parseJson docBytes of
      Left err -> die (prog ++ ": JSON parse error: " ++ err)
      Right val -> return val
  spec <-
    case projectEqualWorker
      (WantedWorker (cfgUnit cfg) (cfgModule cfg) (cfgName cfg) (cfgNs cfg))
      (MethodSpec (cfgOwner cfg) (cfgMethod cfg) 0 1)
      (cfgDocSha cfg)
      (cfgSrcSha cfg)
      docVal of
      Left why -> die (prog ++ ": refused: " ++ why)
      Right got -> return got
  plan <-
    case lowerEqualWorker spec of
      Left why -> die (prog ++ ": lowering refused: " ++ why)
      Right got -> return got
  putStr (encodePlan plan)
  exitSuccess
  where
    die msg = hPutStrLn stderr msg >> exitWith (ExitFailure 1)

-- | Read a file as strict UTF-8 text: explicit 'utf8' decoding
-- (never locale-dependent, never one-Char-per-byte), fully forced
-- before a bracketed close. Undecodable bytes refuse loudly with
-- rc 1 instead of parsing as mojibake. The text feeds the document
-- parser; the digests bound into the plan come from the caller's
-- assertion flags over the raw file bytes (established providers),
-- never from re-hashing here.
--
-- Profile limit (marked, not claimed): non-ASCII input is decoded
-- exactly, but full UTF-8 identifier coverage is not qualified
-- here; the ASCII production profile is the qualified path.
readBytes :: String -> FilePath -> IO String
readBytes prog path = do
  content <-
    catchIOError
      (bracket
        (openFile path ReadMode)
        hClose
        (\h -> do
          hSetEncoding h utf8
          body <- hGetContents h
          let n = length body
          n `seq` return body))
      (\e -> do
        hPutStrLn stderr (prog ++ ": cannot read file (or not valid UTF-8): " ++ path ++ ": " ++ show e)
        exitWith (ExitFailure 1))
  return content

parseArgs :: [String] -> Either String Config
parseArgs [] = Left "missing DOC argument"
parseArgs (docPath : rest) = do
  flags <- parseFlags rest emptyFlags
  unit <- reqFlag "--worker UNIT" (fUnit flags)
  modName <- reqFlag "--worker MODULE" (fModule flags)
  name <- reqFlag "--worker NAME" (fName flags)
  ns <- reqFlag "--worker NS" (fNs flags)
  source <- reqFlag "--source" (fSource flags)
  docSha <- reqFlag "--doc-sha256" (fDocSha flags)
  srcSha <- reqFlag "--source-sha256" (fSrcSha flags)
  owner <- reqFlag "--method-owner" (fOwner flags)
  method <- reqFlag "--method-name" (fMethod flags)
  checkHex "--doc-sha256" docSha
  checkHex "--source-sha256" srcSha
  Right
    (Config docPath unit modName name ns source docSha srcSha owner method)
  where
    reqFlag _ (Just v) = Right v
    reqFlag flagName Nothing = Left ("missing required " ++ flagName)

-- | A digest assertion is 64 lowercase-or-uppercase hex chars (the
-- producer-attested form 'PlanAdmission.checkHash' re-validates).
checkHex :: String -> String -> Either String ()
checkHex flag text =
  if length text == 64 && all isHexChar text
    then Right ()
    else Left (flag ++ " digest is not 64 hex chars")
  where
    isHexChar c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

parseFlags :: [String] -> Flags -> Either String Flags
parseFlags [] flags = Right flags
parseFlags ("--worker" : u : m : n : s : rest) flags =
  if fUnit flags /= Nothing
    then Left "duplicate --worker"
    else parseFlags rest (flags {fUnit = Just u, fModule = Just m, fName = Just n, fNs = Just s})
parseFlags ("--source" : p : rest) flags =
  if fSource flags /= Nothing
    then Left "duplicate --source"
    else parseFlags rest (flags {fSource = Just p})
parseFlags ("--doc-sha256" : h : rest) flags =
  if fDocSha flags /= Nothing
    then Left "duplicate --doc-sha256"
    else parseFlags rest (flags {fDocSha = Just h})
parseFlags ("--source-sha256" : h : rest) flags =
  if fSrcSha flags /= Nothing
    then Left "duplicate --source-sha256"
    else parseFlags rest (flags {fSrcSha = Just h})
parseFlags ("--method-owner" : o : rest) flags =
  if fOwner flags /= Nothing
    then Left "duplicate --method-owner"
    else parseFlags rest (flags {fOwner = Just o})
parseFlags ("--method-name" : mn : rest) flags =
  if fMethod flags /= Nothing
    then Left "duplicate --method-name"
    else parseFlags rest (flags {fMethod = Just mn})
parseFlags ("--worker" : _) _ = Left "--worker needs exactly 4 values: UNIT MODULE NAME NS"
parseFlags ("--source" : _) _ = Left "--source needs exactly 1 value"
parseFlags ("--doc-sha256" : _) _ = Left "--doc-sha256 needs exactly 1 value"
parseFlags ("--source-sha256" : _) _ = Left "--source-sha256 needs exactly 1 value"
parseFlags ("--method-owner" : _) _ = Left "--method-owner needs exactly 1 value"
parseFlags ("--method-name" : _) _ = Left "--method-name needs exactly 1 value"
parseFlags ("--bank-x" : _) _ = Left "--bank-x removed: production banks are fixed 0/1"
parseFlags ("--bank-y" : _) _ = Left "--bank-y removed: production banks are fixed 0/1"
parseFlags (unknown : _) _ = Left ("unknown argument: " ++ unknown)
