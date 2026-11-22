-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Standalone Phase B driver: compile a post-unarise JSTG JSON document
-- straight to LLVM bitcode, a relocatable object, or a native
-- executable. No @.ll@ text is produced at any stage: the document is
-- decoded with 'Jstg.Ast.readAstDoc' after 'MstgToLlvmBitcode.normalizeDocVersion'
-- (which admits frontend @2.3-draft@ under the Revision-4 V-opt rule),
-- lowered with 'MstgToLlvmBitcode.lowerDocWith', serialized with the pure-Haskell
-- 'LlvmBitcodeWriter', and (optionally) assembled and linked with the
-- system @clang@ driver (which reads @.bc@ directly).
--
-- Usage:
--
-- > mstg-llvm-driver --from-jstg IN.jstg.json -o OUT.bc [--main NAME]
-- >   [--info-layout fat-slot|got]
-- >   [--compile-obj OUT.o] [--link-exe EXE] [--clang-bin CLANG]
-- >   [--hs-producer TOK... --]
--
-- @--info-layout@ selects the post-@TNTC@ info-table model: @fat-slot@
-- (default, inline tags only) or @got@ (dense @__ghc_entry_got@ entry
-- table plus split @.rodata@ @__ghc_info_table@, zero casts, zero
-- @prefix@ data).
--
-- @--from-jstg IN@ selects a @.jstg.json@ input document. A @.hs@
-- input is accepted only together with @--hs-producer@: its tokens
-- form an argv vector in which @{hs}@ is replaced by the Haskell
-- source path and @{json}@ by an owned scratch @.jstg.json@ path (no
-- shell involved); the producer must write a JSTG 2.2 document there.
--
-- Exit status: 0 success; 1 lowering, compilation or link failure;
-- 2 usage error.
module Main (main) where

import Jstg.Ast (AstDoc, readAstDoc)
import Jstg.Json (parseJson)
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvmBitcode
  ( InfoLayout (..)
  , lowerDocWithLayout
  , normalizeDocVersion
  , parseInfoLayout
  )

import qualified Data.ByteString as BS
import Data.List (isPrefixOf, isSuffixOf)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), takeDirectory)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

-- ---------------------------------------------------------------------------
-- * Options
-- ---------------------------------------------------------------------------

data Opts = Opts
  { optInput :: Maybe FilePath
  , optOutput :: Maybe FilePath
  , optMain :: Maybe String
  , optCompileObj :: Maybe FilePath
  , optLinkExe :: Maybe FilePath
  , optClangBin :: FilePath
  , optProducer :: [String]
  , optInfoLayout :: InfoLayout
  }

defaultOpts :: Opts
defaultOpts = Opts
  { optInput = Nothing
  , optOutput = Nothing
  , optMain = Nothing
  , optCompileObj = Nothing
  , optLinkExe = Nothing
  , optClangBin = "clang"
  , optProducer = []
  , optInfoLayout = InfoFatSlot
  }

parseOpts :: [String] -> Either String Opts
parseOpts = go defaultOpts
  where
    go opts [] = Right opts
    go opts ("--from-jstg" : input : rest) =
      go opts { optInput = Just input } rest
    go opts ("-o" : out : rest) =
      go opts { optOutput = Just out } rest
    go opts ("--main" : name : rest) =
      go opts { optMain = Just name } rest
    go opts ("--compile-obj" : out : rest) =
      go opts { optCompileObj = Just out } rest
    go opts ("--link-exe" : out : rest) =
      go opts { optLinkExe = Just out } rest
    go opts ("--clang-bin" : bin : rest) =
      go opts { optClangBin = bin } rest
    go opts ("--info-layout" : layout : rest) =
      case parseInfoLayout layout of
        Left err -> Left err
        Right parsed -> go opts { optInfoLayout = parsed } rest
    go opts (flag : rest)
      | "--info-layout=" `isPrefixOf` flag =
          case parseInfoLayout (drop (length "--info-layout=") flag) of
            Left err -> Left err
            Right parsed -> go opts { optInfoLayout = parsed } rest
    go opts ("--hs-producer" : rest)
      | not (null (optProducer opts)) = Left "--hs-producer given twice"
      | otherwise = case break (== "--") rest of
          (toks, _ : more)
            | not (null toks) -> go opts { optProducer = toks } more
          _ -> Left "--hs-producer needs TOK... -- terminator"
    go _ (flag : _)
      | flag `elem` ["--from-jstg", "-o", "--main", "--compile-obj"
                    , "--link-exe", "--clang-bin", "--info-layout"] =
          Left (flag ++ " needs an argument")
    go _ (flag : _) = Left ("unknown flag: " ++ flag)

usage :: String -> IO a
usage msg = do
  prog <- getProgName
  hPutStrLn stderr (prog ++ ": " ++ msg)
  hPutStrLn stderr
    ("usage: " ++ prog ++ " --from-jstg IN.jstg.json -o OUT.bc [--main NAME]"
      ++ " [--info-layout fat-slot|got]"
      ++ " [--compile-obj OUT.o] [--link-exe EXE] [--clang-bin CLANG]"
      ++ " [--hs-producer TOK... --]")
  exitWith (ExitFailure 2)

-- ---------------------------------------------------------------------------
-- * Pipeline
-- ---------------------------------------------------------------------------

-- | Atomically write a file (no torn @.bc@ on interruption).
atomicWriteFile :: FilePath -> BS.ByteString -> IO ()
atomicWriteFile final content = do
  let tmp = final ++ ".tmp"
  BS.writeFile tmp content
  renameFile tmp final

-- | Decode one JSTG document file.
readDocFile :: FilePath -> IO AstDoc
readDocFile path = do
  content <- readFile path
  value <- case parseJson content of
    Left err -> fail ("JSON parse error in " ++ path ++ ": " ++ err)
    Right value -> pure value
  normalized <- case normalizeDocVersion value of
    Left err -> fail ("JSTG version error in " ++ path ++ ": " ++ err)
    Right normalized -> pure normalized
  case readAstDoc normalized of
    Left err -> fail ("JSTG read error in " ++ path ++ ": " ++ err)
    Right doc -> pure doc

-- | Run the @.hs@ producer template, substituting @{hs}@ and @{json}@.
runProducer :: [String] -> FilePath -> FilePath -> IO ()
runProducer template hsPath jsonPath = do
  let argv = map substitute template
      substitute tok = case tok of
        "{hs}" -> hsPath
        "{json}" -> jsonPath
        _ -> tok
  case argv of
    [] -> fail "--hs-producer template is empty"
    (bin : args) -> do
      (code, _out, err) <- readProcessWithExitCode bin args ""
      case code of
        ExitSuccess -> pure ()
        ExitFailure n ->
          fail ("producer failed (exit " ++ show n ++ "):\n" ++ err)

-- | Resolve the input to a @.jstg.json@ path, running the producer
-- for @.hs@ inputs into owned scratch.
resolveInput :: Opts -> IO FilePath
resolveInput opts = case optInput opts of
  Nothing -> usage "--from-jstg IN is required"
  Just input
    | ".jstg.json" `isSuffixOf` input -> pure input
    | ".hs" `isSuffixOf` input -> case optProducer opts of
        [] ->
          usage ".hs input needs --hs-producer TOK... (no frontend is spawned by default)"
        template -> do
          let dir = takeDirectory input </> "mstg-tmp"
          createDirectoryIfMissing True dir
          let jsonPath = dir </> "produced.jstg.json"
          runProducer template input jsonPath
          pure jsonPath
    | otherwise -> usage "input must end in .jstg.json or .hs"

compileObj :: Opts -> FilePath -> FilePath -> IO ()
compileObj opts bcPath objPath = do
  (code, _out, err) <-
    readProcessWithExitCode (optClangBin opts)
      ["-O2", "-c", bcPath, "-o", objPath] ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure n ->
      fail ("clang -c failed (exit " ++ show n ++ "):\n" ++ err)

linkExe :: Opts -> [FilePath] -> FilePath -> IO ()
linkExe opts inputs exePath = do
  (code, _out, err) <-
    readProcessWithExitCode (optClangBin opts)
      (["-O2", "-Wl,-dead_strip"] ++ inputs ++ ["-o", exePath]) ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure n ->
      fail ("clang link failed (exit " ++ show n ++ "):\n" ++ err)

main :: IO ()
main = do
  args <- getArgs
  opts <- either usage pure (parseOpts args)
  outPath <- case optOutput opts of
    Nothing -> usage "-o OUT.bc is required"
    Just path -> pure path
  inputPath <- resolveInput opts
  doc <- readDocFile inputPath
  modul <- case lowerDocWithLayout (optInfoLayout opts) (optMain opts) doc of
    Left err -> fail ("lowering failed: " ++ err)
    Right modul -> pure modul
  createDirectoryIfMissing True (takeDirectory outPath)
  atomicWriteFile outPath (encodeModule modul)
  hPutStrLn stderr
    ("mstg-llvm-driver: wrote " ++ outPath
      ++ " [info-layout=" ++ show (optInfoLayout opts) ++ "]")
  case (optCompileObj opts, optLinkExe opts) of
    (Just obj, Just exe) -> do
      compileObj opts outPath obj
      linkExe opts [obj] exe
    (Just obj, Nothing) -> compileObj opts outPath obj
    (Nothing, Just exe) -> linkExe opts [outPath] exe
    (Nothing, Nothing) -> pure ()
