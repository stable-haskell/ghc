-- SPDX-License-Identifier: Apache-2.0
-- | @mstg-wasmgc@: standalone MSTG 3.0 to WebAssembly 3.0 WasmGC
-- compiler. Reads one module (@.bmstg@, @.mstg@ or @.jstg.json@),
-- optionally runs the 6-pass 'MstgOpt' pipeline, lowers it with
-- 'MstgToWasmGc', verifies the emitted bytes with 'WasmGcVerifier'
-- and writes the verified @.wasm@ atomically. Pure Haskell, zero
-- external tool or Python calls.
--
-- @mstg-wasmgc [--opt-mstg 0|6|all] [--entry name] [-o OUT.wasm] [IN]@
module Main where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import Data.List (isSuffixOf)
import Data.Word (Word8)
import qualified Jstg.Ast as JA
import Jstg.Json (parseJson)
import MstgAst
import MstgBridge (fromJstgDoc)
import MstgCodec (thawBinary, thawText, utf8ToString)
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
  }

defaultOptions :: Options
defaultOptions = Options "all" "main" Nothing Nothing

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
    go opts ("--opt-mstg" : v : rest)
      | v == "0" || v == "6" || v == "all" = go (opts {optPasses = v}) rest
      | otherwise = Left ("unknown --opt-mstg: " ++ v ++ " (want 0|6|all)")
    go opts ("--entry" : v : rest) = go (opts {optEntry = v}) rest
    go opts ("-o" : v : rest) = go (opts {optOutput = Just v}) rest
    go _ (flag : _)
      | isFlag flag = Left ("unknown flag: " ++ flag)
    go opts (path : rest) = case optInput opts of
      Just _ -> Left "at most one input file"
      Nothing -> go (opts {optInput = Just path}) rest
    -- See Note [B3 WasmGC Emit Perf]: dash test without allocating
    -- a prefix.
    isFlag :: String -> Bool
    isFlag ('-' : _) = True
    isFlag _ = False

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("mstg-wasmgc: " ++ msg) >> exitFailure

-- | Read one 'MstgModule' from raw bytes: BMSTG magic tries binary,
-- a leading @\{@ tries JSTG JSON, otherwise MSTG S-expression text.
-- A @.jstg.json@ suffix forces the JSTG path.
decodeInput :: Maybe FilePath -> BS.ByteString -> Either String MstgModule
decodeInput path bytes
  | maybe False (".jstg.json" `isSuffixOf`) path = decodeJstg
  | maybe False (".bmstg" `isSuffixOf`) path = thawBinary bytes
  | maybe False (".mstg" `isSuffixOf`) path = thawText bytes
  | BS.isPrefixOf magic bytes = thawBinary bytes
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
    Just path -> BS.readFile path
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
