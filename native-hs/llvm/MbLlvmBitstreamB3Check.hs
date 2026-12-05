-- SPDX-License-Identifier: Apache-2.0
-- | B3 bitstream / reader / Cmm->LLVM / IR-quality check for the
-- multibackend LLVM lane: abbreviation-driven bitstream packing,
-- zero-copy word\/VBR decoding ('Bitstream', 'BitstreamReader',
-- 'LlvmBitcodeReader'), tighter Cmm->LLVM lowering
-- ('CmmLlvmToBitcode') and IR quality metrics ('LlvmIrQualityAudit').
--
-- Every leg runs against hand-built 'LlvmModule' fixtures through the
-- real 'encodeModule' \/ 'thawBitcode' \/ 'auditModuleQuality' code,
-- then against external oracles (LLVM 21 @llvm-bcanalyzer@,
-- @opt -passes=verify@, @llvm-dis@, @llc@ + @clang@ link\/run):
--
-- * regression: the B3 fail-closed gates (string-table slice
--   offset\/length overflow, unbounded-stack record\/array\/operand
--   decoding, unknown abbreviation ids, blob length overruns) refuse
--   loudly; the pre-fix tree misreads the overflowing slice as a
--   truncated name and exhausts the stack on huge records;
-- * positive (+): a valid two-function module encodes, thaw succeeds,
--   re-encoding is byte-identical, the thawed module equals the
--   original, the S-expression projection round-trips, the audit gate
--   passes with zero spurious casts and full prototype agreement, and
--   the bitcode verifies cleanly (including @llvm-dis@ round-trip and
--   an @llc@ + @clang@ link\/run differential exiting 42);
-- * negative (-): bad magic, truncated and bit-flipped bitstreams fail
--   closed in the reader and are rejected by the external tools; a
--   bogus @LLVM_BIN@ fails closed naming the missing tool.
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/<hash\>-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
--   -Wmissing-export-lists -threaded -rtsopts \
--   -inative-hs\/llvm --make \
--   native-hs\/llvm\/MbLlvmBitstreamB3Check.hs \
--   -outputdir \/tmp\/mb-b3-bitstream\/obj -o \/tmp\/mb-b3-bitstream\/bin\/mb-b3-bitstream-check
-- MB_B3_BITSTREAM_WORKDIR=\/tmp\/mb-b3-bitstream-work LLVM_BIN=<llvm-21.1.8>\/bin \
--   \/tmp\/mb-b3-bitstream\/bin\/mb-b3-bitstream-check
-- @
module Main (main) where

import Bitstream
import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import BitcodeSexpr (freezeBcSexpr, thawBcSexpr)
import LlvmIrQualityAudit
  (auditModuleQuality, moduleQualityMetrics, noExemptions,
   ModuleQualityMetrics (..))

import Control.Monad (unless, when)
import Data.List (isInfixOf, isSuffixOf, sort)
import Data.Word (Word32)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import System.Directory
  (createDirectoryIfMissing, doesDirectoryExist, doesFileExist,
   findExecutable, listDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process
  (CreateProcess (..), StdStream (..), createProcess, proc,
   readProcessWithExitCode, waitForProcess)

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

-- | A named check with a skip reason ('Nothing' runs it).
data Leg = Leg String (IO (Maybe Bool))

runLeg :: Leg -> IO Bool
runLeg (Leg name act) = do
  outcome <- act
  case outcome of
    Just True -> do
      putStrLn ("PASS " ++ name)
      pure True
    Just False -> do
      putStrLn ("FAIL " ++ name)
      pure False
    Nothing -> do
      putStrLn ("SKIP " ++ name)
      pure True

-- | Expect a reader refusal naming the given fragment (pure, so
-- legs stay total and diagnostics name the leg).
expectLeftPure :: String -> Either String a -> Bool
expectLeftPure fragment result = case result of
  Left err -> fragment `isInfixOf` err
  Right _ -> False

-- | Environment override with a pinned default.
envDefault :: String -> String -> IO String
envDefault var def = do
  found <- lookupEnv var
  pure (case found of
    Just value -> value
    Nothing -> def)

-- ---------------------------------------------------------------------------
-- * Tools
-- ---------------------------------------------------------------------------

-- | Discover an LLVM 21 tool dir: @LLVM_BIN@ wins, else the first
-- (sorted) @/nix/store/*-llvm-21.1.8/bin@ carrying every oracle. The
-- exact store hash varies per machine, so no single pinned path is
-- right everywhere; the version suffix keeps discovery exact.
discoverLlvmBin :: IO (Maybe FilePath)
discoverLlvmBin = do
  haveStore <- doesDirectoryExist "/nix/store"
  if not haveStore
    then pure Nothing
    else do
      entries <- listDirectory "/nix/store"
      let cands = sort
            [ "/nix/store" </> entry </> "bin"
            | entry <- entries, "-llvm-21.1.8" `isSuffixOf` entry
            ]
          toolNames = ["llvm-bcanalyzer", "opt", "llvm-dis"]
      found <- findFirst (hasTools toolNames) cands
      pure found
  where
    hasTools :: [String] -> FilePath -> IO Bool
    hasTools tools dir =
      all id <$> mapM (\t -> doesFileExist (dir </> t)) tools
    findFirst :: (a -> IO Bool) -> [a] -> IO (Maybe a)
    findFirst _ [] = pure Nothing
    findFirst p (x : xs) = do
      ok <- p x
      if ok then pure (Just x) else findFirst p xs

-- | Resolve the oracle tool dir, failing closed with a loud message.
needLlvmBin :: IO FilePath
needLlvmBin = do
  envBin <- lookupEnv "LLVM_BIN"
  case envBin of
    Just dir -> do
      ok <- doesDirectoryExist dir
      if ok
        then pure dir
        else do
          hPutStrLn stderr ("missing tool dir for LLVM_BIN=" ++ dir)
          exitFailure
    Nothing -> do
      found <- discoverLlvmBin
      case found of
        Just dir -> pure dir
        Nothing -> do
          hPutStrLn stderr
            "no LLVM 21 oracle tools: set LLVM_BIN to a *-llvm-21.1.8/bin dir"
          exitFailure

needExe :: FilePath -> String -> IO FilePath
needExe dir tool = do
  let path = dir </> tool
  ok <- doesFileExist path
  if ok
    then pure path
    else do
      hPutStrLn stderr ("missing tool: " ++ path)
      exitFailure

-- | Run a tool, capturing output. Prints stderr (truncated) on failure.
runTool :: FilePath -> [String] -> IO Bool
runTool cmd args = do
  (code, _out, err) <- readProcessWithExitCode cmd args ""
  case code of
    ExitSuccess -> pure True
    ExitFailure n -> do
      hPutStrLn stderr
        ("command failed (" ++ show n ++ "): " ++ unwords (cmd : args))
      hPutStrLn stderr (take 2000 err)
      pure False

resetDir :: FilePath -> IO ()
resetDir dir = do
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir

-- ---------------------------------------------------------------------------
-- * Positive fixture: two-function module through the real pipeline
-- ---------------------------------------------------------------------------

i64 :: LlvmType
i64 = TyInt 64

i32 :: LlvmType
i32 = TyInt 32

addDef :: LlvmFunc
addDef = LlvmFunc "f_add" LExternal VDefault CCC i64
  [(i64, []), (i64, [])] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i64 (ValArg 0) (ValArg 1)
    , IRet (Just (i64, ValTmp 0)) ]])

-- | @main@ returns @40 + 2 = 42@ through a direct call and a
-- truncation, exercising call prototype agreement end to end.
mainDef :: LlvmFunc
mainDef = LlvmFunc "main" LExternal VDefault CCC i32 [] [] [ANounwind]
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCC (TyFun i64 [i64, i64] False)
        (ValGlobal "f_add") [ValConst (ConstInt i64 40)
                            , ValConst (ConstInt i64 2)] []
    , ICast CTrunc (ValTmp 0) i32
    , IRet (Just (i32, ValTmp 1)) ]])

counterG :: LlvmGlobal
counterG = LlvmGlobal "g_counter" LInternal VDefault False i64
  (Just (ConstInt i64 0)) Nothing (Just 8) UANone []

tableG :: LlvmGlobal
tableG = LlvmGlobal "g_table" LExternal VDefault True
  (TyArray 3 i64)
  (Just (ConstArray [ConstInt i64 1, ConstInt i64 2, ConstInt i64 3]))
  (Just "__DATA,__const") (Just 8) UANone []

fixture :: LlvmModule
fixture = LlvmModule "" "" "b3fixture" [counterG, tableG] []
  [addDef, mainDef] False

-- ---------------------------------------------------------------------------
-- * Crafted regression inputs (raw bitstream primitives)
-- ---------------------------------------------------------------------------

blkModule, blkTypeNew, blkStrtab :: Word32
blkModule = 8
blkTypeNew = 17
blkStrtab = 23

-- | A complete bitstream: magic, one module block holding the given
-- records (plus optional nested blocks such as the type block), then
-- the top-level string-table block the reader requires
-- ('interpretTop' insists on exactly one top-level @STRTAB_BLOCK@).
-- @ENTER_SUBBLOCK@ headers are bit-packed directly after the previous
-- record (as the real writer emits them): no 'align32' precedes
-- 'enterBlock', whose zero padding would itself decode as @END_BLOCK@.
withModule :: BW () -> ByteString -> ByteString
withModule modBody strContent = runBW $ do
  emitMagic
  enterBlock blkModule 2
  modBody
  exitBlock
  enterBlock blkStrtab 3
  aid <- defineAbbrev [OpLit 1, OpBlob]
  emitAbbrev aid [AVBlob strContent]
  exitBlock

typeBlockOneI64 :: BW ()
typeBlockOneI64 = do
  enterBlock blkTypeNew 2
  emitUnabbrev 1 [1]
  emitUnabbrev 7 [64]
  exitBlock

-- | Slice @(off=1, len=huge)@ over a 10-byte table: the pre-B3
-- @o + l@ sum wraps past 'maxBound', so the slice is misread as the
-- 9-byte tail instead of refused.
sliceOverflowBytes :: ByteString
sliceOverflowBytes = withModule (do
  emitUnabbrev 1 [2]
  emitUnabbrev 7
    [ 1, fromIntegral (maxBound :: Int)
    , 0, 0, 0, 0, 0, 0, 0, 0
    , 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 ]
  typeBlockOneI64)
  (BS.pack (map fromIntegral [48 .. 57 :: Int]))

-- | A VERSION record with 200000 operands: constant-stack decoding
-- must still fail closed (VERSION mismatch), never overflow.
manyOpsBytes :: ByteString
manyOpsBytes = withModule (do
  emitBits 3 2
  emitVBR 1 6
  emitVBR 200000 6
  mapM_ (\_ -> emitVBR 0 6) [1 .. (200000 :: Int)])
  (BS.pack [65])

-- | A record code with no defining abbreviation in the block. Code
-- 4 needs a 3-bit block width, so this input has its own header.
-- (No string table: parsing already fails on the unknown id.)
unknownAbbrevBytes :: ByteString
unknownAbbrevBytes = runBW $ do
  emitMagic
  enterBlock blkModule 3
  emitUnabbrev 1 [2]
  emitBits 4 3
  exitBlock

-- | A string-table blob whose declared length (1000) overruns the
-- bytes that follow it. The blob length prefix is followed by the
-- same 32-bit alignment the real 'emitBlob' emits, then only 4 of
-- the 1000 declared bytes.
blobOverrunBytes :: ByteString
blobOverrunBytes = runBW $ do
  emitMagic
  enterBlock blkModule 2
  emitUnabbrev 1 [2]
  typeBlockOneI64
  exitBlock
  enterBlock blkStrtab 3
  aid <- defineAbbrev [OpLit 1, OpBlob]
  emitBits (fromIntegral aid) 3
  emitVBR 1000 6
  align32
  emitRawBytes (BS.pack [65, 66, 67, 68])
  exitBlock

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

regressionLegs :: [Leg]
regressionLegs =
  [ Leg "regression: strtab slice overflow refuses precisely" $ do
      pure (Just (expectLeftPure "string table slice out of range"
                    (thawBitcode sliceOverflowBytes)))
  , Leg "regression: overflowing slice is not silently truncated" $ do
      pure (Just (case thawBitcode sliceOverflowBytes of
        Left _ -> True
        Right _ -> False))
  , Leg "regression: many-operand record fails closed on VERSION" $ do
      pure (Just (expectLeftPure "VERSION" (thawBitcode manyOpsBytes)))
  , Leg "regression: unknown abbreviation id refuses" $ do
      pure (Just (expectLeftPure "unknown abbreviation id"
                    (thawBitcode unknownAbbrevBytes)))
  , Leg "regression: blob length overrun refuses" $ do
      pure (Just (expectLeftPure "end of input"
                    (thawBitcode blobOverrunBytes)))
  ]

positiveLegs :: FilePath -> FilePath -> [Leg]
positiveLegs llvmBin work =
  [ Leg "positive: fixture encodes and thaw succeeds" $ do
      pure (Just (case thawBitcode (encodeModule fixture) of
        Left _ -> False
        Right _ -> True))
  , Leg "positive: re-encode is byte-identical" $ do
      let bs = encodeModule fixture
      pure (Just (case thawBitcode bs of
        Left _ -> False
        Right m -> encodeModule m == bs))
  , Leg "positive: thawed module equals the original" $ do
      pure (Just (thawBitcode (encodeModule fixture) == Right fixture))
  , Leg "positive: sexpr projection round-trips" $ do
      let bs = encodeModule fixture
      pure (Just (case thawBitcode bs of
        Left _ -> False
        Right m -> thawBcSexpr (freezeBcSexpr m) == Right m))
  , Leg "positive: audit gate passes with clean metrics" $ do
      let bs = encodeModule fixture
      pure (Just (case thawBitcode bs of
        Left _ -> False
        Right m ->
          let qm = moduleQualityMetrics noExemptions m
          in auditModuleQuality m == Right ()
             && mqmSpuriousCasts qm == 0
             && mqmProtoAgree qm == mqmProtoTotal qm
             && mqmProtoTotal qm == 1
             && mqmDefined qm == 2
             && mqmBlocks qm == 2
             && mqmInsts qm == 5))
  , Leg "positive: bcanalyzer accepts fixture" $ do
      bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
      let bc = work </> "fixture.bc"
      BS.writeFile bc (encodeModule fixture)
      ok <- runTool bcanalyzer [bc]
      pure (Just ok)
  , Leg "positive: opt verify accepts fixture" $ do
      opt <- needExe llvmBin "opt"
      let bc = work </> "fixture.bc"
      BS.writeFile bc (encodeModule fixture)
      ok <- runTool opt ["-passes=verify", "-o", "/dev/null", bc]
      pure (Just ok)
  , Leg "positive: llvm-dis round-trips fixture" $ do
      dis <- needExe llvmBin "llvm-dis"
      opt <- needExe llvmBin "opt"
      let bc = work </> "fixture.bc"
          ll = work </> "fixture.ll"
      BS.writeFile bc (encodeModule fixture)
      okDis <- runTool dis ["-o", ll, bc]
      if not okDis
        then pure (Just False)
        else do
          hasLl <- doesFileExist ll
          if not hasLl
            then pure (Just False)
            else do
              ok <- runTool opt ["-passes=verify", "-o", "/dev/null", ll]
              pure (Just ok)
  , Leg "positive: linked executable exits 42" $ do
      llc <- needExe llvmBin "llc"
      clangPath <- findExecutable "clang"
      case clangPath of
        Nothing -> pure Nothing
        Just clang -> do
          let bc = work </> "fixture.bc"
              obj = work </> "fixture.o"
              exe = work </> "fixture-run"
          BS.writeFile bc (encodeModule fixture)
          okLlc <- runTool llc ["-filetype=obj", bc, "-o", obj]
          if not okLlc
            then pure (Just False)
            else do
              okLink <- runTool clang [obj, "-o", exe]
              if not okLink
                then pure (Just False)
                else do
                  (_, _, _, ph) <-
                    createProcess (proc exe []) { std_out = NoStream
                                                , std_err = NoStream }
                  code <- waitForProcess ph
                  pure (Just (code == ExitFailure 42))
  ]

negativeLegs :: FilePath -> FilePath -> [Leg]
negativeLegs llvmBin work =
  [ Leg "negative: bad magic refuses" $ do
      let bad = BS.pack [0xDE, 0xC0, 0x17, 0x0B, 0, 0, 0, 0]
      pure (Just (expectLeftPure "wrapper" (thawBitcode bad)))
  , Leg "negative: truncated bitcode refuses" $ do
      let bs = encodeModule fixture
          cut = BS.take (BS.length bs - 4) bs
      pure (Just (case thawBitcode cut of
        Left _ -> True
        Right _ -> False))
  , Leg "negative: bit-flip in block length refuses" $ do
      let bs = encodeModule fixture
          flipped = BS.concat [BS.take 8 bs, BS.pack [0xFF]
                              , BS.drop 9 bs]
      pure (Just (case thawBitcode flipped of
        Left _ -> True
        Right _ -> False))
  , Leg "negative: corrupt magic rejected by opt+llvm-dis" $ do
      opt <- needExe llvmBin "opt"
      dis <- needExe llvmBin "llvm-dis"
      let bad = work </> "bad-magic.bc"
      BS.writeFile bad (BS.pack [0xDE, 0xC0, 0x17, 0x0B, 0, 0, 0, 0])
      okOpt <- runTool opt ["-passes=verify", "-o", "/dev/null", bad]
      okDis <- runTool dis ["-o", "/dev/null", bad]
      pure (Just (not okOpt && not okDis))
  , Leg "negative: truncated rejected by bcanalyzer+opt+dis" $ do
      bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
      opt <- needExe llvmBin "opt"
      dis <- needExe llvmBin "llvm-dis"
      let bs = encodeModule fixture
          cut = work </> "truncated.bc"
      BS.writeFile cut (BS.take (BS.length bs - 4) bs)
      okBc <- runTool bcanalyzer [cut]
      okOpt <- runTool opt ["-passes=verify", "-o", "/dev/null", cut]
      okDis <- runTool dis ["-o", "/dev/null", cut]
      pure (Just (not okBc && not okOpt && not okDis))
  , Leg "negative: unknown abbrev refused by opt" $ do
      opt <- needExe llvmBin "opt"
      let bad = work </> "unknown-abbrev.bc"
      BS.writeFile bad unknownAbbrevBytes
      okOpt <- runTool opt ["-passes=verify", "-o", "/dev/null", bad]
      pure (Just (not okOpt))
  ]

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  llvmBin <- needLlvmBin
  work <- envDefault "MB_B3_BITSTREAM_WORKDIR" "/tmp/mb-b3-bitstream-work"
  resetDir work
  let legs = regressionLegs
             ++ positiveLegs llvmBin work
             ++ negativeLegs llvmBin work
  results <- mapM runLeg legs
  unless (and results) exitFailure
  exitSuccess
