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
import MstgToLlvmBitcode
  ( InfoLayout (..)
  , docInterfaceProtosFor
  , docSigMapFor
  , lowerDocWithLayoutTarget
  , normalizeDocVersion
  , parseInfoLayout
  , resolveTargetLayout
  , stripDeadMetadataBinds
  , targetDataLayout
  )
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
  }

parseOpts :: [String] -> Either String Opts
parseOpts = go defaultOpts
  where
    -- '--from-jstg-mod' members accumulate prepended (O(1) per flag)
    -- and are reversed once at the end, so parsing stays linear in
    -- the member count instead of paying a quadratic @++@ snoc per
    -- flag. The completed list keeps command-line order.
    go opts [] = Right opts { optMods = reverse (optMods opts) }
    go opts ("--from-jstg" : input : rest)
      | Just _ <- optInput opts = Left "--from-jstg given twice"
      | otherwise = go opts { optInput = Just input } rest
    go opts ("--from-jstg-mod" : spec : rest) =
      case break (== '=') spec of
        (name, '=' : path)
          | not (null name) && not (null path) ->
              go opts { optMods = (name, path) : optMods opts } rest
        _ -> Left "--from-jstg-mod needs NAME=PATH"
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
      | flag `elem` ["--from-jstg", "--from-jstg-mod", "-o", "--main"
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

-- | Extra @clang@ flags for an explicit cross target. The object
-- step compiles @.bc@ for the requested triple; natively-linked
-- executables stay on the host (cross linking needs a target
-- sysroot, which this driver does not invent).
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
compileMulti :: Opts -> IO [FilePath]
compileMulti opts = do
  outDir <- case optOutDir opts of
    Nothing -> usage "--from-jstg-mod needs --out-dir DIR"
    Just dir -> pure dir
  rawDocs <- mapM (readDocFile . snd) (optMods opts)
  -- Library members have no @main@ root, so their auto-generated
  -- 'Typeable' metadata would otherwise chase refused external
  -- identifiers; drop the unreferenced metadata unit-wide while
  -- keeping genuinely unused exports.
  target <- resolveTarget opts
  let docs = stripDeadMetadataBinds rawDocs
  ifaces <- mapM (collectIface target) (zip (map fst (optMods opts)) docs)
  sigmaps <- mapM (collectSigMap target) (zip (map fst (optMods opts)) docs)
  unionAll <- case unionAgreeing "interface prototype" ifaces of
    Left err -> fail ("interface conflict: " ++ err)
    Right union -> pure union
  unionSig <- case unionAgreeing "signature" sigmaps of
    Left err -> fail ("signature conflict: " ++ err)
    Right union -> pure union
  lowered <- mapM (lowerOne target unionAll unionSig) (zip (map fst (optMods opts)) docs)
  sealed <- case sealLinkUnit (optEntry opts) lowered of
    Left err -> fail ("link-unit sealing failed: " ++ err)
    Right sealed -> pure sealed
  let withLTO = map (applyLTO (optThinLTO opts)) sealed
  createDirectoryIfMissing True outDir
  mapM (writeMember outDir) withLTO
  where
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
  if null (optMods opts)
    then runSingle opts
    else runMulti opts

runSingle :: Opts -> IO ()
runSingle opts = do
  outPath <- case optOutput opts of
    Nothing -> usage "-o OUT.bc is required"
    Just path -> pure path
  inputPath <- resolveInput opts
  doc <- readDocFile inputPath
  target <- resolveTarget opts
  modul <- case lowerDocWithLayoutTarget
                  (optInfoLayout opts) (optMain opts) target Map.empty Map.empty doc of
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

runMulti :: Opts -> IO ()
runMulti opts = do
  case optCompileObj opts of
    Just _ ->
      usage "multi-module mode uses --obj-dir DIR, not --compile-obj"
    Nothing -> pure ()
  case dupModNames (map fst (optMods opts)) of
    [] -> pure ()
    (name : _) ->
      usage ("duplicate --from-jstg-mod module: " ++ name)
  case optInput opts of
    Just _ ->
      usage "pick one mode: --from-jstg or --from-jstg-mod"
    Nothing -> pure ()
  bcPaths <- compileMulti opts
  linkInputs <- compileMultiObjs opts bcPaths
  case optLinkExe opts of
    Just exe -> linkExe opts linkInputs exe
    Nothing -> pure ()
