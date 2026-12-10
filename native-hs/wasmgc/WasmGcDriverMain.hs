-- SPDX-License-Identifier: Apache-2.0
-- | @mstg-wasmgc@: standalone MSTG 3.0 to WebAssembly 3.0 WasmGC
-- compiler. Reads one module (@.bmstg@, @.mstg@ or @.jstg.json@),
-- optionally runs the 6-pass 'MstgOpt' pipeline, lowers it with
-- 'MstgToWasmGc', verifies the emitted bytes with 'WasmGcVerifier'
-- and writes the verified @.wasm@ atomically. Pure Haskell, zero
-- external tool or Python calls.
--
-- @mstg-wasmgc [-O0|-O1|-O2|--opt-mstg[=0|6|all|none]] [--entry name]
--             [-o OUT.wasm] [--from-mstg[=IN|-]] [IN]@
module Main where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf, isSuffixOf)
import Data.Word (Word8)
import qualified Jstg.Ast as JA
import Jstg.Json (parseJson)
import MstgAst
import MstgBridge (fromJstgDoc)
import MstgCodec (roundTripBinaryBytes, thawText, utf8ToString)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToWasmGc (compileModule)
import System.Directory (removeFile, renameFile)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WasmGcBinaryWriter (writeWasmEither)
import WasmGcVerifier (verifyWasmGcBytes)

data Options = Options
  { optPasses :: String
  , optEntry :: String
  , optOutput :: Maybe FilePath
  , optInput :: Maybe FilePath
  , optFromMstg :: Bool
  }

defaultOptions :: Options
defaultOptions = Options "all" "main" Nothing Nothing False

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Argument parsing below is on the compiler-driver hot path (every
-- 'mstg-wasmgc' invocation). The B3 touch parses the same grammar
-- with direct comparisons instead of list-membership scans
-- ('elem' over the pass vocabulary, 'take 1' allocating a prefix
-- to test the flag dash): identical accepts and identical
-- refusals, no per-argument allocation.
parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = Right opts
    -- Note [W273 driver -O level spellings]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- Pipe chains carry an optimization level on every stage
    -- (@-O0@/@-O1@/@-O2@, plus @-O@ and @--opt-mstg[@=0|6|all|none@]),
    -- so this driver accepts the same level door as the sibling
    -- resumable stages instead of refusing @-O*@ as unknown flags.
    -- @-O0@ selects no pipeline; @-O@/@-O1@/@-O2@ select the default
    -- pipeline (the last level flag wins). The legacy separate-arg
    -- @--opt-mstg 0|6|all@ forms keep working; a bare @--opt-mstg@
    -- not followed by one of those values means "all" and leaves the
    -- next argument to normal parsing. Any other @-O*@ or
    -- @--opt-mstg=*@ refuses fail-closed.
    go opts ("--opt-mstg" : v : rest)
      | v == "0" = go (opts {optPasses = "0"}) rest
      | v == "6" || v == "all" = go (opts {optPasses = "all"}) rest
      | otherwise = go (opts {optPasses = "all"}) (v : rest)
    go opts ("--opt-mstg" : rest) = go (opts {optPasses = "all"}) rest
    go opts ("--entry" : v : rest) = go (opts {optEntry = v}) rest
    go opts ("-o" : v : rest) = go (opts {optOutput = Just v}) rest
    -- Note [Resumable --from-mstg in the WasmGC driver]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- Resumable-IR re-entry mirrors the sibling pipe stages
    -- (@MstgPipeMain@ \/ @UnifiedInTreePipeline@): @--from-mstg@ takes
    -- an optional separate operand (a plain path or @-@ for stdin; a
    -- following flag or end of argv leaves the input as stdin), the
    -- @--from-mstg=IN@ spelling requires a non-empty value, and the
    -- source is single-use: a second @--from-mstg@ or a positional
    -- input alongside it fails closed before any byte is read.
    go opts ("--from-mstg" : rest) = case rest of
      (val : more)
        | val == "-" || not (isFlag val) -> withFrom val more
      _ -> withFrom "-" rest
      where
        withFrom src more = case optInput opts of
          Just _ -> Left "at most one --from-mstg source"
          Nothing -> go (opts {optInput = Just src, optFromMstg = True}) more
    go opts ("-" : rest) = case optInput opts of
      Just _ -> Left "at most one input file"
      Nothing -> go (opts {optInput = Just "-"}) rest
    go opts (flag : rest)
      | isFlag flag = case optLevelFlag flag of
          -- See Note [W273 driver -O level spellings].
          Just (Right lvl) -> go (opts {optPasses = lvl}) rest
          Just (Left err) -> Left err
          _ -> case fromMstgVal flag of
            Just "" -> Left "empty argument to --from-mstg"
            Just val -> case optInput opts of
              Just _ -> Left "at most one --from-mstg source"
              Nothing -> go (opts {optInput = Just val, optFromMstg = True}) rest
            Nothing -> Left ("unknown flag: " ++ flag)
    go opts (path : rest) = case (optFromMstg opts, optInput opts) of
      (True, _) -> Left "cannot combine --from-mstg with positional inputs"
      (_, Just _) -> Left "at most one input file"
      _ -> go (opts {optInput = Just path}) rest
    -- See Note [W273 driver -O level spellings]: accepted levels
    -- normalize to "0" (no pipeline) or "all" (default pipeline);
    -- any other -O* or --opt-mstg=* flag is a loud refusal, never
    -- silently ignored.
    optLevelFlag :: String -> Maybe (Either String String)
    optLevelFlag flag
      | flag == "-O0" || flag == "--opt-mstg=none" || flag == "--opt-mstg=0"
          = Just (Right "0")
      | flag == "-O" || flag == "-O1" || flag == "-O2"
          || flag == "--opt-mstg=all" || flag == "--opt-mstg=6"
          = Just (Right "all")
      | "-O" `isPrefixOf` flag
          = Just (Left ("unknown optimization level: " ++ flag))
      | "--opt-mstg=" `isPrefixOf` flag
          = Just (Left ("unknown --opt-mstg level: " ++ flag))
      | otherwise = Nothing
    fromMstgVal :: String -> Maybe String
    fromMstgVal flag
      | "--from-mstg=" `isPrefixOf` flag = Just (drop (length "--from-mstg=") flag)
      | otherwise = Nothing
    -- See Note [B3 WasmGC Emit Perf]: dash test without allocating
    -- a prefix.
    isFlag :: String -> Bool
    isFlag ('-' : _) = True
    isFlag _ = False

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("mstg-wasmgc: " ++ msg) >> exitFailure

-- Note [Canonical .bmstg refusal in the WasmGC driver]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every binary path below (.bmstg suffix, BMSTG magic, or a
-- @--from-mstg@ stream) decodes through 'roundTripBinaryBytes':
-- thaw, then demand the re-frozen bytes equal the input. Bad
-- magic\/version, truncation, trailing bytes and non-canonical
-- lengths therefore fail closed with no output, matching the
-- @ghc --from-mstg@ pipe contract in 'StgMultiTargetPipeline'.
-- See Note [Resumable --from-mstg in the WasmGC driver].

-- | Read one 'MstgModule' from raw bytes: BMSTG magic tries binary,
-- a leading @\{@ tries JSTG JSON, otherwise MSTG S-expression text.
-- A @.jstg.json@ suffix forces the JSTG path. See Note [Canonical
-- .bmstg refusal in the WasmGC driver].
decodeInput :: Maybe FilePath -> BS.ByteString -> Either String MstgModule
decodeInput path bytes
  | maybe False (".jstg.json" `isSuffixOf`) path = decodeJstg
  | maybe False (".bmstg" `isSuffixOf`) path = roundTripBinaryBytes bytes
  | maybe False (".mstg" `isSuffixOf`) path = thawText bytes
  | BS.isPrefixOf magic bytes = roundTripBinaryBytes bytes
  | otherwise = case dropSpace (BS.unpack bytes) of
      (0x7B : _) -> decodeJstg
      _ -> thawText bytes
  where
    magic = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]
    decodeJstg = do
      text <- utf8ToString bytes
      val <- parseJson text
      doc <- JA.readAstDoc val
      fromJstgDoc wasmGcProfile doc
    dropSpace = dropWhile isSpaceByte
    isSpaceByte :: Word8 -> Bool
    isSpaceByte c = c == 0x20 || c == 0x0A || c == 0x09 || c == 0x0D

findEntry :: MstgModule -> String -> Either String MstgIdent
findEntry mm name =
  case [binderIdent b | item <- mstgItems mm, b <- boundBindersItem item, miName (binderIdent b) == name] of
    (ident : _) -> Right ident
    [] -> Left ("unknown entry: " ++ name)

atomicWrite :: FilePath -> BS.ByteString -> IO ()
atomicWrite out bytes = do
  let tmp = out ++ ".tmp"
  BS.writeFile tmp bytes
  renamed <- try (renameFile tmp out) :: IO (Either SomeException ())
  case renamed of
    Right () -> return ()
    Left err -> do
      _ <- try (removeFile tmp) :: IO (Either SomeException ())
      failWith ("rename failed: " ++ show err)

-- Note [Checked emission in the mstg-wasmgc driver]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The shipped @mstg-wasmgc@ binary must serialize through the
-- fail-closed 'writeWasmEither' gate, never the historic wrapping
-- 'writeWasm' path. Lowering produces unbounded 'Integer'
-- literals ('MstgToWasmGc.parseDecimal' accepts any decimal run, and
-- 'litInt' embeds it in 'I_I64Const'), so a crafted input literal
-- outside @[-2^63, 2^63 - 1]@ would otherwise wrap modulo 2^64 and
-- emit silently miscompiled bytes that still pass the byte verifier.
-- Valid modules encode byte-identically, so the gate only turns
-- silent miscompilation into a loud @writer:@ refusal.
-- See Note [Const varint bounds in the WasmGC writer].
main :: IO ()
main = do
  args <- getArgs
  opts <- either failWith return (parseArgs args)
  input <- case optInput opts of
    Nothing -> BS.getContents
    Just "-" -> BS.getContents
    Just path -> do
      readBack <- try (BS.readFile path) :: IO (Either SomeException BS.ByteString)
      case readBack of
        Left err -> failWith ("cannot read input " ++ path ++ ": " ++ show err)
        Right bytes -> return bytes
  mm0 <- either failWith return (decodeInput (optInput opts) input)
  mm <- case optPasses opts of
    "0" -> return mm0
    _ -> case runMstgPipeline (defaultOptEnv wasmGcProfile) defaultPipeline mm0 of
      Left _ -> failWith "mstg-opt pipeline failed lint"
      Right m2 -> return m2
  entry <- either failWith return (findEntry mm (optEntry opts))
  wmod <- either failWith return (compileModule wasmGcProfile mm entry)
  -- See Note [Checked emission in the mstg-wasmgc driver].
  bytes <- either failWith return (writeWasmEither wmod)
  _ <- either failWith return (verifyWasmGcBytes bytes)
  case optOutput opts of
    Nothing -> BS.putStr bytes
    Just out -> atomicWrite out bytes
