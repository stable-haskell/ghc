{-# LANGUAGE CPP #-}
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
-- Usage (resumable pipe, @ghc | ghc@):
--
-- > <producer> --dump-mstg | mstg-llvm-driver --from-mstg - -o OUT.bc
-- > cat Lib.bmstg | mstg-llvm-driver --from-mstg-mod Lib=-
-- >   --from-mstg-mod Main=Main.mstg --entry-module Main
-- >   --out-dir OUTDIR [--link-exe EXE]
--
-- @--from-mstg@ reads one MSTG document (text or @.bmstg@ binary,
-- auto-detected) from stdin (or @--from-mstg=PATH@), bridges it with
-- @MstgBridge.toJstgDoc@ and lowers it; @-o -@ (or no @-o@ in pipe
-- mode) writes raw @.bc@ to stdout, so stages compose over Unix
-- pipes. @--dump-mstg@ echoes the normalized MSTG text to stderr,
-- keeping stdout bitcode-clean. At most one multi-module member may
-- read stdin (See Note [Resumable LLVM Pipe]). The MSTG bridge is
-- compiled only under @WITH_MSTG_PIPE@ (the Phase-B Makefile target
-- builds without @native-hs\/mstg@ on the include path); without it
-- @--from-mstg@ is refused fail-closed.
--
-- Usage (single module):
--
-- > mstg-llvm-driver --from-jstg IN.jstg.json -o OUT.bc [--main NAME]
-- >   [--info-layout fat-slot|got]
-- >   [--compile-obj OUT.o] [--link-exe EXE] [--clang-bin CLANG]
-- >   [--hs-producer TOK... --]
--
-- Usage (multi-module link unit, sealed by 'MstgLlvmMultiLink'):
--
-- > mstg-llvm-driver --from-jstg-mod Lib=Lib.jstg.json
-- >   --from-jstg-mod Main=Main.jstg.json --entry-module Main
-- >   --out-dir OUTDIR [--thinlto] [--info-layout got]
-- >   [--obj-dir OBJDIR] [--link-exe EXE] [--clang-bin CLANG]
-- >   [--main NAME]
--
-- Every @--from-jstg-mod@ document is a normalized JSTG JSON document
-- (@.jstg.json@, or any JSON-encoded @.mstg@\/@.bmstg@ spelling the
-- same contract); @--entry-module@ owns the shared nursery and the
-- unified GOT tables and must define @main@.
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
import LlvmBitcodeAst (LlvmModule)
import LlvmBitcodeWriter (encodeModule)
import MstgLlvmMultiLink (LinkMember (..), enableThinLTO, sealLinkUnit, unionAgreeing)
import MstgToLlvm (validatePipeMembers)
#if defined(WITH_MSTG_PIPE)
import MstgToLlvm (checkPipeStreamBytes)
#endif
import MstgToLlvmBitcode
  ( InfoLayout (..)
  , docInterfaceProtosFor
  , docSigMapFor
  , lowerDocWithLayoutTarget
  , normalizeDocVersion
  , parseInfoLayout
  , readAstDocBytes
  , resolveTargetLayout
  , stripDeadMetadataBinds
  , targetDataLayout
  )
#if defined(WITH_MSTG_PIPE)
import MstgBridge (toJstgDoc)
import MstgCodec (freezeText, thawAny)
#endif
import Control.Exception (evaluate)
import qualified Data.Map.Strict as Map

import qualified Data.ByteString as BS
import Data.List (isPrefixOf, isSuffixOf, stripPrefix)
import Data.Maybe (fromMaybe)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), takeBaseName, takeDirectory)
import System.Info (os)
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
  , optMods :: [(String, FilePath)]
  , optEntry :: String
  , optThinLTO :: Bool
  , optOutDir :: Maybe FilePath
  , optObjDir :: Maybe FilePath
  , optTarget :: Maybe String
  , optFromMstg :: Maybe String
  , optMstgMods :: [(String, FilePath)]
  , optDumpMstg :: Bool
  , optOptLevel :: Maybe Int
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
  , optMods = []
  , optEntry = "Main"
  , optThinLTO = False
  , optOutDir = Nothing
  , optObjDir = Nothing
  , optTarget = Nothing
  , optFromMstg = Nothing
  , optMstgMods = []
  , optDumpMstg = False
  , optOptLevel = Nothing
  }

parseOpts :: [String] -> Either String Opts
parseOpts = go defaultOpts
  where
    optLevelFlag :: String -> Maybe Int
    optLevelFlag a
      | a == "-O0" || a == "--opt-mstg=none" = Just 0
      | a == "-O1" || a == "-O2" || a == "-O" || a == "--opt-mstg"
          || a == "--opt-mstg=all" = Just 1
      | otherwise = Nothing
    isBadOptFlag :: String -> Bool
    isBadOptFlag a =
      take 2 a == "-O" || "--opt-mstg=" `isPrefixOf` a
    -- '--from-jstg-mod' members accumulate prepended (O(1) per flag)
    -- and are reversed once at the end, so parsing stays linear in
    -- the member count instead of paying a quadratic @++@ snoc per
    -- flag. The completed list keeps command-line order.
    go opts [] = Right opts
      { optMods = reverse (optMods opts)
      , optMstgMods = reverse (optMstgMods opts)
      }
    go opts ("--from-jstg" : input : rest)
      | Just _ <- optInput opts = Left "--from-jstg given twice"
      | otherwise = go opts { optInput = Just input } rest
    go opts ("--from-jstg-mod" : spec : rest) =
      case break (== '=') spec of
        (name, '=' : path)
          | not (null name) && not (null path) ->
              go opts { optMods = (name, path) : optMods opts } rest
        _ -> Left "--from-jstg-mod needs NAME=PATH"
    go opts ("--from-mstg" : "-" : rest)
      | Just _ <- optFromMstg opts = Left "--from-mstg given twice"
      | otherwise = go opts { optFromMstg = Just "-" } rest
    go opts ("--from-mstg" : path : rest)
      | Just _ <- optFromMstg opts = Left "--from-mstg given twice"
      | not (null path) && not ("-" `isPrefixOf` path) =
          go opts { optFromMstg = Just path } rest
    go opts ("--from-mstg" : rest)
      | Just _ <- optFromMstg opts = Left "--from-mstg given twice"
      | otherwise = go opts { optFromMstg = Just "-" } rest
    go opts (flag : rest)
      | Just path <- stripPrefix "--from-mstg=" flag =
          if null path
            then Left "--from-mstg needs a path or -"
            else case optFromMstg opts of
              Just _ -> Left "--from-mstg given twice"
              Nothing -> go opts { optFromMstg = Just path } rest
    go opts ("--from-mstg-mod" : spec : rest) =
      case break (== '=') spec of
        (name, '=' : path)
          | not (null name) && not (null path) ->
              go opts { optMstgMods = (name, path) : optMstgMods opts } rest
        _ -> Left "--from-mstg-mod needs NAME=PATH"
    go opts ("--dump-mstg" : rest) =
      go opts { optDumpMstg = True } rest
    -- See Note [W272 pipe opt levels]: @-O0@/@-O1@/@-O2@ (plus @-O@ and
    -- @--opt-mstg[@=all|none@]) ride the pipe chain; last wins. The
    -- level is recorded (and echoed on stderr) but lowering is
    -- unchanged -- optimization already happened upstream in MSTG.
    go opts (flag : rest)
      | Just lvl <- optLevelFlag flag =
          go opts { optOptLevel = Just lvl } rest
      | isBadOptFlag flag =
          Left ("unknown optimization level: " ++ flag)
    go opts ("--entry-module" : name : rest)
      | null name = Left "--entry-module needs a non-empty MODULE"
      | otherwise = go opts { optEntry = name } rest
    go opts ("--thinlto" : rest) =
      go opts { optThinLTO = True } rest
    go opts ("--out-dir" : dir : rest) =
      go opts { optOutDir = Just dir } rest
    go opts ("--obj-dir" : dir : rest) =
      go opts { optObjDir = Just dir } rest
    go opts ("--target" : triple : rest)
      | null triple = Left "--target needs a non-empty TRIPLE"
      | otherwise = go opts { optTarget = Just triple } rest
    go opts (flag : rest)
      | "--target=" `isPrefixOf` flag =
          -- See Note [B3 LLVM Core Perf]: 'stripPrefix' matches in
          -- a single pass; the guard guarantees the prefix, so the
          -- fallback never fires.
          case fromMaybe flag (stripPrefix "--target=" flag) of
            "" -> Left "--target needs a non-empty TRIPLE"
            triple -> go opts { optTarget = Just triple } rest
    go opts ("-o" : out : rest) =
      go opts { optOutput = Just out } rest
    go opts ("--main" : name : rest)
      | null name = Left "--main needs a non-empty NAME"
      | otherwise = go opts { optMain = Just name } rest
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
          -- See Note [B3 LLVM Core Perf]: single-pass 'stripPrefix'
          -- (same guaranteed-prefix fallback as '--target=' above).
          case parseInfoLayout
                 (fromMaybe flag (stripPrefix "--info-layout=" flag)) of
            Left err -> Left err
            Right parsed -> go opts { optInfoLayout = parsed } rest
    go opts ("--hs-producer" : rest)
      | not (null (optProducer opts)) = Left "--hs-producer given twice"
      | otherwise = case break (== "--") rest of
          (toks, _ : more)
            | not (null toks) -> go opts { optProducer = toks } more
          _ -> Left "--hs-producer needs TOK... -- terminator"
    go _ (flag : _)
      | flag `elem` ["--from-jstg", "--from-jstg-mod", "--from-mstg-mod", "-o", "--main"
                    , "--compile-obj", "--link-exe", "--clang-bin"
                    , "--info-layout", "--entry-module", "--out-dir"
                    , "--obj-dir", "--target"] =
          Left (flag ++ " needs an argument")
    go _ (flag : _) = Left ("unknown flag: " ++ flag)

usage :: String -> IO a
usage msg = do
  prog <- getProgName
  hPutStrLn stderr (prog ++ ": " ++ msg)
  hPutStrLn stderr
    ("usage: " ++ prog ++ " --from-jstg IN.jstg.json -o OUT.bc [--main NAME]"
      ++ " [--info-layout fat-slot|got] [--target TRIPLE]"
      ++ " [--compile-obj OUT.o] [--link-exe EXE] [--clang-bin CLANG]"
      ++ " [--hs-producer TOK... --]\n"
      ++ "   or pipe: " ++ prog ++ " --from-mstg [-] -o OUT.bc|- [--dump-mstg]"
      ++ " [--from-jstg - -o -]\n"
      ++ "   or: " ++ prog ++ " --from-jstg-mod NAME=PATH [--from-jstg-mod ...]"
      ++ " --entry-module MOD --out-dir DIR [--thinlto]"
      ++ " [--info-layout got] [--target TRIPLE] [--obj-dir DIR] [--link-exe EXE]"
      ++ " [--clang-bin CLANG]")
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

-- | Read the whole stdin stream once (pipe stages must not see a
-- lazy half-read stream when the thaw refuses corrupt input).
readStdinBytes :: IO BS.ByteString
readStdinBytes = do
  bs <- BS.getContents
  _ <- evaluate (BS.length bs)
  pure bs

-- | Read one MSTG member: @\"-\"@ is stdin, any other path is a file
-- (text @.mstg@ or binary @.bmstg@, auto-detected by 'thawAny').
-- The stream gate refuses empty input before the thaw, the thaw
-- refuses corrupt/truncated/trailing bytes, and 'toJstgDoc' refuses
-- shapes the LLVM lowering cannot represent -- all fail-closed.
-- With @--dump-mstg@ the normalized MSTG text goes to stderr so a
-- @.bc@ on stdout stays byte-clean. See Note [Resumable LLVM Pipe].
readMstgDoc :: Opts -> String -> IO AstDoc
#if defined(WITH_MSTG_PIPE)
-- | Strict .bmstg header gate (w272-s10c): @BMSTG@ streams must
-- carry the exact 8-byte @BMSTG\\x03\\x00\\x00@ header. Mirrors
-- @checkBmstgHeader@ in @ghc-ir-pipe@.
bmstgMagicBytes :: BS.ByteString
bmstgMagicBytes = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00]

checkBmstgHeader :: BS.ByteString -> Either String ()
checkBmstgHeader bs
  | BS.take 5 bs == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]
      && BS.take 8 bs /= bmstgMagicBytes =
      Left "bad .bmstg magic/version (want BMSTG\\x03\\x00\\x00)"
  | otherwise = Right ()

readMstgDoc opts path = do
  bs <- if path == "-" then readStdinBytes else BS.readFile path
  case checkPipeStreamBytes bs >> checkBmstgHeader bs of
    Left err -> fail (err ++ " in " ++ path)
    Right () -> pure ()
  mm <- case thawAny bs of
    Left err -> fail ("MSTG thaw error in " ++ path ++ ": " ++ err)
    Right mm -> pure mm
  if optDumpMstg opts
    then BS.hPutStr stderr (freezeText mm)
    else pure ()
  case toJstgDoc mm of
    Left err -> fail ("MSTG bridge error in " ++ path ++ ": " ++ err)
    Right doc -> pure doc
#else
readMstgDoc _ path =
  fail ("mstg-llvm-driver: --from-mstg needs a WITH_MSTG_PIPE build"
    ++ " (-DWITH_MSTG_PIPE -inative-hs/mstg); refused member " ++ path)
#endif

-- | Read one JSTG member: @\"-\"@ streams JSON from stdin through
-- 'readAstDocBytes'; other paths keep the file decoder.
readJstgDoc :: String -> IO AstDoc
readJstgDoc "-" = do
  bs <- readStdinBytes
  case readAstDocBytes bs of
    Left err -> fail ("JSTG stream error on stdin: " ++ err)
    Right doc -> pure doc
readJstgDoc path = readDocFile path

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

-- | Extra @clang@ flags pinning the resolved module triple. The
-- object and link steps compile @.bc@ for exactly the triple the
-- module was lowered with (the caller stamps the resolved triple
-- into 'optTarget' after 'resolveTarget'): without the pin, clang's
-- host default triple (e.g. @arm64-apple-macosx14.0.0@) overrides the
-- module triple (@arm64-apple-macosx@) and trips
-- @-Woverride-module@, fatal under @-Wall -Werror@ (w274-s10b).
-- Cross linking still needs a target sysroot, which this driver does
-- not invent.
targetArgs :: Opts -> [String]
targetArgs opts = case optTarget opts of
  Nothing -> []
  Just triple -> ["--target=" ++ triple]

-- | Resolve the module @(triple, datalayout)@: the host default
-- without @--target@; otherwise the authoritative @clang
-- --target=<triple>@ datalayout when the clang query succeeds, the
-- explicit 'targetDataLayout' registry when it does not, and a loud
-- refusal when neither supplies the triple (fail closed: no
-- little-endian fallback for a big-endian target).
resolveTarget :: Opts -> IO (String, String)
resolveTarget opts = case optTarget opts of
  Nothing -> either fail pure (resolveTargetLayout Nothing)
  Just triple -> do
    queried <- queryClangLayout (optClangBin opts) triple
    case queried of
      Just resolved -> pure resolved
      Nothing -> either fail pure (targetDataLayout triple)

-- | Query @clang --target=<triple> -S -emit-llvm@ for the
-- authoritative @(triple, datalayout)@, exactly as
-- 'LlvmBitcodeDriver' queries the host layout. 'Nothing' when clang
-- fails or its output does not parse (the registry is tried next).
queryClangLayout :: FilePath -> String -> IO (Maybe (String, String))
queryClangLayout clang triple = do
  (code, out, _err) <- readProcessWithExitCode clang
    ["--target=" ++ triple, "-S", "-emit-llvm", "-o", "-", "-x", "c", "/dev/null"] ""
  case code of
    ExitSuccess -> pure (parseTarget out)
    _ -> pure Nothing
  where
    parseTarget text = do
      layout <- findValue "target datalayout = \"" text
      name <- findValue "target triple = \"" text
      pure (name, layout)
    findValue prefix text = case
      [value | line <- lines text, Just value <- [stripPrefixLine prefix line]] of
      (value : _) -> Just value
      [] -> Nothing
    -- See Note [B3 LLVM Core Perf]: one left-to-right pass.
    -- 'stripPrefix' matches without 'length'-then-'drop', and
    -- 'stripQuote' drops exactly one trailing '"' without either
    -- reversed copy of the old double-'reverse' form. Same
    -- contract: 'Just' the value iff the line carries the prefix
    -- and ends in '"'.
    stripPrefixLine prefix line =
      stripPrefix prefix line >>= stripQuote
      where
        stripQuote [] = Nothing
        stripQuote [c] = if c == '"' then Just [] else Nothing
        stripQuote (c : cs) = (c :) <$> stripQuote cs

compileObj :: Opts -> FilePath -> FilePath -> IO ()
compileObj opts bcPath objPath = do
  (code, _out, err) <-
    readProcessWithExitCode (optClangBin opts)
      (["-O2", "-c", bcPath, "-o", objPath] ++ targetArgs opts) ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure n ->
      fail ("clang -c failed (exit " ++ show n ++ "):\n" ++ err)

-- Note [OS-specific dead-strip link flags]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Mach-O @ld64@ dead-strips unreachable atoms with @-dead_strip@, but
-- GNU @ld@ rejects that spelling outright (x86_64-linux-9 job-1677):
--
-- @
-- ld: Error: unable to disambiguate: -dead_strip (did you mean --dead_strip ?)
-- @
--
-- so an unconditional @-Wl,-dead_strip@ fails every link leg on ELF.
-- ELF links therefore use @-Wl,--gc-sections@, which can only collect
-- what lives in its own section, so the ELF leg also passes
-- @-ffunction-sections@ and @-fdata-sections@: the @.bc@ inputs are
-- compiled by the same @clang@ invocation, so the flags apply to their
-- codegen and unreferenced sections stay collectable. 'linkFlagsFor'
-- keeps the selection pure so tests pin the mapping (@darwin@ goes to
-- @-Wl,-dead_strip@, every other host OS goes to @-Wl,--gc-sections@).
--
-- | Dead-strip link flags for a host OS (@System.Info.os@).
-- See Note [OS-specific dead-strip link flags].
linkFlagsFor :: String -> [String]
linkFlagsFor hostOs
  | hostOs == "darwin" = ["-O2", "-Wl,-dead_strip"]
  | otherwise = ["-O2", "-ffunction-sections", "-fdata-sections", "-Wl,--gc-sections"]

linkExe :: Opts -> [FilePath] -> FilePath -> IO ()
linkExe opts inputs exePath = do
  let lto = ["-flto=thin" | optThinLTO opts]
  -- @-lm@ after the inputs: transcendental primops lower to exact
  -- libm calls ('tan', 'asinhf', ...) and LLVM float intrinsics
  -- expand to the same calls at @-O2@. Darwin bundles libm in
  -- libSystem (a no-op there); the GNU driver needs it explicitly.
  -- The dead-strip linker flag follows the host OS (GNU @ld@ rejects
  -- the Mach-O spelling). See Note [OS-specific dead-strip link flags].
  (code, _out, err) <-
    readProcessWithExitCode (optClangBin opts)
      (linkFlagsFor os ++ lto ++ targetArgs opts ++ inputs ++ ["-lm", "-o", exePath]) ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure n ->
      fail ("clang link failed (exit " ++ show n ++ "):\n" ++ err)

-- | Lower, seal and write one multi-module link unit: every member is
-- lowered against the union of all members' interfaces, sealed with
-- 'sealLinkUnit' (single nursery owner, unified GOT tables, sealed
-- cross-module prototypes), optionally ThinLTO-summarized, and
-- written to @OUTDIR\/<Module>.bc@.
compileMulti :: Opts -> IO (String, [FilePath])
compileMulti opts = do
  outDir <- case optOutDir opts of
    Nothing -> usage "--from-jstg-mod needs --out-dir DIR"
    Just dir -> pure dir
  case validatePipeMembers (optEntry opts)
         (optMods opts ++ optMstgMods opts) of
    Left err -> fail ("pipe member refusal: " ++ err)
    Right () -> pure ()
  namedDocs <- mapM readNamed
    ([(n, Left p) | (n, p) <- optMods opts]
      ++ [(n, Right p) | (n, p) <- optMstgMods opts])
  let rawDocs = map snd namedDocs
      memberNames = map fst namedDocs
  -- Library members have no @main@ root, so their auto-generated
  -- 'Typeable' metadata would otherwise chase refused external
  -- identifiers; drop the unreferenced metadata unit-wide while
  -- keeping genuinely unused exports.
  target <- resolveTarget opts
  let docs = stripDeadMetadataBinds rawDocs
  ifaces <- mapM (collectIface target) (zip memberNames docs)
  sigmaps <- mapM (collectSigMap target) (zip memberNames docs)
  unionAll <- case unionAgreeing "interface prototype" ifaces of
    Left err -> fail ("interface conflict: " ++ err)
    Right union -> pure union
  unionSig <- case unionAgreeing "signature" sigmaps of
    Left err -> fail ("signature conflict: " ++ err)
    Right union -> pure union
  lowered <- mapM (lowerOne target unionAll unionSig) (zip memberNames docs)
  sealed <- case sealLinkUnit (optEntry opts) lowered of
    Left err -> fail ("link-unit sealing failed: " ++ err)
    Right sealed -> pure sealed
  let withLTO = map (applyLTO (optThinLTO opts)) sealed
  createDirectoryIfMissing True outDir
  paths <- mapM (writeMember outDir) withLTO
  pure (fst target, paths)
  where
    readNamed (name, Left path) = (name,) <$> readJstgDoc path
    readNamed (name, Right path) = (name,) <$> readMstgDoc opts path
    collectIface target (name, doc) = case docInterfaceProtosFor target doc of
      Left err -> fail ("interface collection failed for " ++ name
        ++ ": " ++ err)
      Right iface -> pure iface
    collectSigMap target (name, doc) = case docSigMapFor target doc of
      Left err -> fail ("signature collection failed for " ++ name
        ++ ": " ++ err)
      Right sigmap -> pure sigmap
    lowerOne target unionAll unionSig (name, doc) = do
      let mainOverride =
            if name == optEntry opts then optMain opts else Nothing
      modul <- case lowerDocWithLayoutTarget
                      (optInfoLayout opts) mainOverride target unionAll unionSig doc of
        Left err -> fail ("lowering failed for " ++ name ++ ": " ++ err)
        Right modul -> pure modul
      pure (LinkMember name modul)
    applyLTO thin member
      | thin = member { lmModule = enableThinLTO (lmModule member) }
      | otherwise = member
    writeMember outDir member = do
      let path = outDir </> lmName member ++ ".bc"
          modul :: LlvmModule
          modul = lmModule member
      atomicWriteFile path (encodeModule modul)
      hPutStrLn stderr
        ("mstg-llvm-driver: wrote " ++ path
          ++ " [info-layout=" ++ show (optInfoLayout opts)
          ++ (if optThinLTO opts then ",thinlto" else "") ++ "]")
      pure path

-- | First duplicated module name, or '[]' when all names are unique.
dupModNames :: [String] -> [String]
dupModNames names =
  [ name | (name, count) <- Map.toList counts, count > (1 :: Int) ]
  where
    counts = Map.fromListWith (+) [(name, 1 :: Int) | name <- names]

compileMultiObjs :: Opts -> [FilePath] -> IO [FilePath]
compileMultiObjs opts bcPaths = case optObjDir opts of
  Nothing -> pure bcPaths
  Just dir -> do
    createDirectoryIfMissing True dir
    mapM (compileOne dir) bcPaths
  where
    compileOne dir bc = do
      let obj = dir </> takeBaseName bc ++ ".o"
      compileObj opts bc obj
      pure obj

main :: IO ()
main = do
  args <- getArgs
  opts <- either usage pure (parseOpts args)
  if null (optMods opts) && null (optMstgMods opts)
    then runSingle opts
    else runMulti opts

runSingle :: Opts -> IO ()
runSingle opts = do
  case (optFromMstg opts, optInput opts) of
    (Just _, Just _) ->
      usage "pick one input: --from-mstg or --from-jstg"
    _ -> pure ()
  (doc, pipeIn) <- case optFromMstg opts of
    Just path -> (, True) <$> readMstgDoc opts path
    Nothing -> case optInput opts of
      Just "-" -> (, True) <$> readJstgDoc "-"
      _ -> do
        inputPath <- resolveInput opts
        (, False) <$> readDocFile inputPath
  target <- resolveTarget opts
  let clangOpts = opts { optTarget = Just (fst target) }
  modul <- case lowerDocWithLayoutTarget
                  (optInfoLayout opts) (optMain opts) target Map.empty Map.empty doc of
    Left err -> fail ("lowering failed: " ++ err)
    Right modul -> pure modul
  let bytes = encodeModule modul
  case optOptLevel opts of
    Just lvl -> hPutStrLn stderr
      ("mstg-llvm-driver: -O" ++ show lvl
        ++ " accepted (MSTG optimized upstream; lowering unchanged)")
    Nothing -> pure ()
  case optOutput opts of
    Just "-" -> writeStdoutBc opts bytes
    Just outPath -> do
      createDirectoryIfMissing True (takeDirectory outPath)
      atomicWriteFile outPath bytes
      hPutStrLn stderr
        ("mstg-llvm-driver: wrote " ++ outPath
          ++ " [info-layout=" ++ show (optInfoLayout opts) ++ "]")
      case (optCompileObj opts, optLinkExe opts) of
        (Just obj, Just exe) -> do
          compileObj clangOpts outPath obj
          linkExe clangOpts [obj] exe
        (Just obj, Nothing) -> compileObj clangOpts outPath obj
        (Nothing, Just exe) -> linkExe clangOpts [outPath] exe
        (Nothing, Nothing) -> pure ()
    Nothing
      | pipeIn -> writeStdoutBc opts bytes
      | otherwise -> usage "-o OUT.bc is required"
  where
    -- Stdout bitcode cannot also feed --compile-obj/--link-exe in
    -- the same invocation: name a file with -o FILE for those.
    writeStdoutBc o bs = case (optCompileObj o, optLinkExe o) of
      (Nothing, Nothing) -> BS.putStr bs
      _ -> usage "-o - (stdout bitcode) cannot combine with --compile-obj/--link-exe; use -o FILE"

runMulti :: Opts -> IO ()
runMulti opts = do
  case optCompileObj opts of
    Just _ ->
      usage "multi-module mode uses --obj-dir DIR, not --compile-obj"
    Nothing -> pure ()
  case dupModNames (map fst (optMods opts ++ optMstgMods opts)) of
    [] -> pure ()
    (name : _) ->
      usage ("duplicate --from-jstg-mod/--from-mstg-mod module: " ++ name)
  case optFromMstg opts of
    Just _ ->
      usage "pick one mode: --from-mstg or --from-mstg-mod"
    Nothing -> pure ()
  case optInput opts of
    Just _ ->
      usage "pick one mode: --from-jstg or --from-jstg-mod/--from-mstg-mod"
    Nothing -> pure ()
  (triple, bcPaths) <- compileMulti opts
  let clangOpts = opts { optTarget = Just triple }
  linkInputs <- compileMultiObjs clangOpts bcPaths
  case optLinkExe opts of
    Just exe -> linkExe clangOpts linkInputs exe
    Nothing -> pure ()

-- Note [W272 pipe opt levels]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @-O0@/@-O1@/@-O2@ (last wins; @-O@/@--opt-mstg[@=all|none@] spell
-- the ends; other @-O*@ refuse exit-2) let an optimization level
-- ride the whole @ghc | ghc | ghc@ chain into this terminal stage.
-- The level never alters lowering here -- MSTG passes already ran
-- upstream in @ghc-ir-pipe --phase=opt-mstg@ -- it is recorded and
-- echoed on stderr so a composed chain stays auditable. Stdout
-- bitcode is byte-identical across accepted levels. The strict
-- 'checkBmstgHeader' gate demands the exact @BMSTG\\x03\\x00\\x00@
-- header (major 3) on @BMSTG@ streams before thaw, mirroring
-- @ghc-ir-pipe@.
--
-- Note [W274 LLVM determinism and corrupt-pipe refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'encodeModule' over the pure lowering is byte-identical across
-- repeats, stdin/file input, binary/text thaw, and every accepted
-- @-O@ spelling; @--dump-mstg@ text rides stderr only, so stdout
-- bitcode stays clean. Corrupt streams (truncation, header or
-- payload bitflip, trailing bytes) refuse at 'checkBmstgHeader'
-- or 'thawAny' before any stdout byte or output file is written.
-- Pinned by @test_goal0037_w274_llvm_determinism_fuzz_triad.py@.
--
-- Note [Resumable LLVM Pipe]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pipe stage composes as @producer --dump-mstg | ghc-ir-pipe
-- --phase=mstg | mstg-llvm-driver --from-mstg - -o - > OUT.bc@:
-- every stage reads one whole stream, refuses empty/corrupt input
-- before emitting anything, and writes its result to stdout so the
-- next stage needs no file spelling. Multi-module links keep the
-- sealed-unit lowering of 'compileMulti'; @--from-mstg-mod NAME=-
-- reads exactly one member from stdin ('validatePipeMembers' in
-- 'MstgToLlvm' refuses a second stdin member, a duplicate name, or
-- a missing entry before any byte is consumed). The MSTG bridge
-- imports live behind @WITH_MSTG_PIPE@ because the Phase-B Makefile
-- target compiles this driver without @native-hs\/mstg@; a plain
-- build refuses @--from-mstg@ fail-closed instead of failing to
-- load a missing module.
