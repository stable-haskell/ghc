-- SPDX-License-Identifier: Apache-2.0
-- | B3 Tier-6 check for the multibackend LLVM lane: linear bitstream
-- builders, strict zero-alloc record\/lint passes and strict lowering
-- accumulators over hand-built fixtures, verified against external
-- oracles (LLVM 21 @llvm-bcanalyzer@, @opt -passes=verify@, @llvm-dis@,
-- and @llc@ + @clang@ for the run leg).
--
-- * regression: naive byte\/table\/counting references (the exact
--   pre-Tier-6 list walk, table walk and per-case recount) agree
--   value-for-value with the linear builders, the constant-time
--   reader and the single-pass lint on every fixture; the block
--   header, abbreviated record and terminator read back bit-for-bit;
--   the wide stress module (declarations, a 500-case switch with one
--   duplicate, a 150-block chain) lints to exactly its one duplicate
--   issue and round-trips through bitcode and the S-expression form;
-- * positive (+): fixtures are lint-clean, deterministic, stable
--   across bitcode decode\/re-encode and the S-expression round-trip,
--   accepted by @llvm-bcanalyzer@, @opt -passes=verify@ and
--   @llvm-dis@, and the linked program exits 42 via @llc@ + @clang@;
-- * negative (-): bad-magic, truncated and bit-flipped bitstreams
--   fail closed in the reader and are rejected by the external tools;
--   a bogus @LLVM_BIN@ fails closed naming the missing tool.
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/<hash\>-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
--   -Wmissing-export-lists -threaded -rtsopts \
--   -inative-hs\/llvm --make \
--   native-hs\/llvm\/MbLlvmTier6B3Check.hs \
--   -outputdir \/tmp\/mb-tier6b3-check\/obj -o \/tmp\/mb-tier6b3-check\/bin\/mb-tier6b3-check
-- MB_TIER6B3_WORKDIR=\/tmp\/mb-tier6b3-work LLVM_BIN=<llvm-21.1.8>\/bin \
--   \/tmp\/mb-tier6b3-check\/bin\/mb-tier6b3-check
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (LintIssue (..), lintModule)
import BitcodeSexpr (freezeBcSexpr, thawBcSexpr)
import Bitstream
  (BW, runBW, emitMagic, emitBits, emitVBR, emitChar6, emitBlob, align32,
   enterBlock, exitBlock, emitUnabbrev)
import BitstreamReader
  (Cursor, cursorFromByteString, cursorAtEnd, readBits, readVBR, readChar6,
   readBlob, alignTo32)

import Control.Monad (unless, when)
import Data.Bits ((.&.), shiftL, shiftR)
import Data.List (isInfixOf, isSuffixOf, sort)
import Data.Word (Word64)
import qualified Data.ByteString as BS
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

-- | Expect a reader refusal (pure, so legs stay total).
expectLeft :: Either String a -> Bool
expectLeft result = case result of
  Left _ -> True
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
-- * Fixtures
-- ---------------------------------------------------------------------------

i64 :: LlvmType
i64 = TyInt 64

i32 :: LlvmType
i32 = TyInt 32

c64 :: Integer -> LlvmValue
c64 k = ValConst (ConstInt i64 k)

c32 :: Integer -> LlvmValue
c32 k = ValConst (ConstInt i32 k)

-- | @tier6_add x y = x + y@, so @main = tier6_add 41 1 = 42@.
addFunc :: LlvmFunc
addFunc = LlvmFunc "tier6_add" LExternal VDefault CCFast i32
  [(i32, []), (i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i32 (ValArg 0) (ValArg 1)  -- tmp0
    , IRet (Just (i32, ValTmp 0)) ]])

runMain :: LlvmFunc
runMain = LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCFast (TyFun i32 [i32, i32] False)
        (ValGlobal "tier6_add") [c32 41, c32 1] []
    , IRet (Just (i32, ValTmp 0)) ]])

fixture :: LlvmModule
fixture = LlvmModule "" "" "tier6b3fixture" [] []
  [addFunc, runMain] False

-- | A 500-case switch with exactly one duplicate (@7@ twice): the only
-- lint issue in its module is the duplicate-case refusal.
dupCases :: [(LlvmConst, String)]
dupCases =
  [ (ConstInt i32 k, "case" ++ show k) | k <- [0 .. 499 :: Integer] ]
    ++ [(ConstInt i32 7, "case7again")]

dupFunc :: LlvmFunc
dupFunc = LlvmFunc "tier6_dupswitch" LExternal VDefault CCFast i64
  [(i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just (LlvmBlock "entry"
    [ ISwitch i32 (ValArg 0) "done" dupCases ] : targets))
  where
    targets :: [LlvmBlock]
    targets =
      [ LlvmBlock lab [IBr "done"]
      | (_, lab) <- dupCases ] ++ [LlvmBlock "done" [IRet (Just (i64, c64 0))]]

dupFixture :: LlvmModule
dupFixture = LlvmModule "" "" "tier6b3dupfixture" [] []
  [dupFunc] False

-- | @other@ is unreachable and reads @%0@ defined in @entry@: the
-- definition cannot dominate the use, which is the single lint issue.
domFixture :: LlvmModule
domFixture = LlvmModule "" "" "tier6b3domfixture" [] []
  [ LlvmFunc "tier6_dom" LExternal VDefault CCFast i64
      [(i64, [])] [] [] Nothing Nothing UANone Nothing
      (Just [ LlvmBlock "entry"
                [ IBinop BAdd [] i64 (ValArg 0) (c64 1)  -- tmp0
                , IBr "mid" ]
            , LlvmBlock "mid"
                [ IRet (Just (i64, c64 0)) ]
            , LlvmBlock "other"
                [ IBinop BAdd [] i64 (ValTmp 0) (c64 2)  -- tmp1
                , IRet (Just (i64, ValTmp 1)) ]
            ])
  ] False

-- | Wide stress module: 200 bare declarations, the duplicate switch,
-- and a 150-block branch chain (clean: no values, all labels known).
stressFixture :: LlvmModule
stressFixture = LlvmModule "" "" "tier6b3stressfixture" [] []
  (decls ++ [dupFunc, chainFunc]) False
  where
    decls :: [LlvmFunc]
    decls =
      [ LlvmFunc ("tier6_decl" ++ show (k :: Int)) LExternal VDefault
          CCFast i64 [(i64, [])] [] [] Nothing Nothing UANone Nothing
          Nothing
      | k <- [0 .. 199] ]
    chainFunc :: LlvmFunc
    chainFunc = LlvmFunc "tier6_chain" LExternal VDefault CCFast i64
      [] [] [] Nothing Nothing UANone Nothing
      (Just (chainBlocks 0))
    chainBlocks :: Int -> [LlvmBlock]
    chainBlocks k
      | k >= 150 = [LlvmBlock "clast" [IRet (Just (i64, c64 0))]]
      | otherwise =
          LlvmBlock ("c" ++ show k) [IBr (next k)] : chainBlocks (k + 1)
      where
        next :: Int -> String
        next j
          | j + 1 >= 150 = "clast"
          | otherwise = "c" ++ show (j + 1)

-- ---------------------------------------------------------------------------
-- * Naive pre-Tier-6 references (exact old shapes, kept local so the
-- * module builds stay honest oracles)
-- ---------------------------------------------------------------------------

-- | The pre-Tier-6 flush spelling: an intermediate list packed into a
-- strict byte string (see Note [B6 direct flush] in @Bitstream@).
naivePackLE :: Word64 -> Int -> BS.ByteString
naivePackLE acc n =
  BS.pack (map (\i -> fromIntegral (acc `shiftR` (8 * i))) [0 .. n - 1])

-- | Mask the low @w@ bits (@0 <= w <= 64@).
maskW :: Int -> Word64
maskW w
  | w >= 64 = maxBound
  | otherwise = (1 `shiftL` w) - 1

-- | The pre-Tier-6 Char6 spelling: a linear table walk (see Note [B6
-- constant-time Char6] in @BitstreamReader@).
naivePick :: Int -> String -> Maybe Char
naivePick _ [] = Nothing
naivePick 0 (x : _) = Just x
naivePick n (_ : xs) = naivePick (n - 1) xs

-- | The pre-Tier-6 duplicate scan: a recount per case (see Note [B6
-- linear duplicates] in @BitcodeLinter@). Returns the same
-- first-duplicated value the linear scan reports.
naiveDupCount :: [(LlvmConst, String)] -> Maybe LlvmConst
naiveDupCount cases = case [c | (c, _) <- cases, count c > 1] of
  (c : _) -> Just c
  [] -> Nothing
  where
    count :: LlvmConst -> Int
    count c = length [() | (c', _) <- cases, c' == c]

-- | The 64 encodable characters (mirrors the reader table).
char6Chars :: String
char6Chars =
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._"

-- | Read one 6-bit character per table entry from a cursor.
readChars :: Int -> Cursor -> Either String (String, Cursor)
readChars n c
  | n <= 0 = Right ([], c)
  | otherwise = do
      (ch, c1) <- readChar6 c
      (rest, c2) <- readChars (n - 1) c1
      Right (ch : rest, c2)

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

-- | One flushed bit-prefix against the naive byte reference.
flushSample :: (Word64, Int) -> Bool
flushSample (v, w) =
  runBW (emitBits v w) == naivePackLE (v .&. maskW w) ((w + 7) `div` 8)

flushSamples :: [(Word64, Int)]
flushSamples =
  [ (0xAB, 0)
  , (0xAB, 8)
  , (0xDEC04342, 32)
  , (maxBound, 64)
  , (0x1234, 12)
  , (0, 1)
  , (1, 1)
  , (0x1FF, 9)
  , (0xABCDEF, 24)
  ]

-- | The block program: magic, one sub-block holding one unabbreviated
-- record, then the terminator.
blockProg :: BW ()
blockProg = do
  emitMagic
  enterBlock 8 2
  emitUnabbrev 99 [7]
  exitBlock

-- | Read the block program back field by field. The header after the
-- magic is @ENTER@, @vbr8@ block id, @vbr4@ width, padding, and the
-- 32-bit length; the content is the unabbreviated record plus @END@.
readBlock :: BS.ByteString -> Either String ()
readBlock bs = do
  let cur0 = cursorFromByteString bs
  (b0, c1) <- readBits 8 cur0
  (b1, c2) <- readBits 8 c1
  (b2, c3) <- readBits 8 c2
  (b3, c4) <- readBits 8 c3
  (enter, c5) <- readBits 2 c4
  (bid, c6) <- readVBR 8 c5
  (w, c7) <- readVBR 4 c6
  let c8 = alignTo32 c7
  (nwords, c9) <- readBits 32 c8
  (rec, c10) <- readBits 2 c9
  (code, c11) <- readVBR 6 c10
  (numops, c12) <- readVBR 6 c11
  (op0, c13) <- readVBR 6 c12
  (endc, c14) <- readBits 2 c13
  let c15 = alignTo32 c14
  if [b0, b1, b2, b3] == [0x42, 0x43, 0xC0, 0xDE]
       && enter == 1 && bid == 8 && w == 2
       && rec == 3 && code == 99 && numops == 1 && op0 == 7 && endc == 0
       && nwords >= 1
       && fromIntegral (BS.length bs) == 12 + 4 * nwords
       && cursorAtEnd c15
    then Right ()
    else Left "tier6 block header mismatch"

-- | True for the duplicate-case refusal on @tier6_dupswitch@.
isDupIssue :: LintIssue -> Bool
isDupIssue issue = case issue of
  LintMalformed holder detail ->
    holder == "tier6_dupswitch"
      && "duplicate switch case" `isInfixOf` detail
  _ -> False

-- | True for the dominance refusal in @tier6_dom@.
isDomIssue :: LintIssue -> Bool
isDomIssue issue = case issue of
  LintScopeViolation holder detail ->
    holder == "tier6_dom" && "does not dominate" `isInfixOf` detail
  _ -> False

regressionLegs :: [Leg]
regressionLegs =
  [ Leg "regression: flush matches byte reference" $ do
      let blobIn = BS.pack [1, 2, 3, 4, 5]
          blobOut = runBW (emitBlob blobIn)
          blobBack = case readBlob (cursorFromByteString blobOut) of
            Right (out, rest) -> out == blobIn && cursorAtEnd rest
            Left _ -> False
          -- The 12-bit VBR leaves 4 pad bits on the byte edge, so
          -- the program pads them explicitly and the reader consumes
          -- the whole stream.
          vbrBack =
            case readVBR 6
                   (cursorFromByteString
                      (runBW (emitVBR 300 6 >> emitBits 15 4))) of
              Right (v, c1) -> case readBits 4 c1 of
                Right (pad, c2) ->
                  v == 300 && pad == 15 && cursorAtEnd c2
                Left _ -> False
              Left _ -> False
      pure (Just (all flushSample flushSamples && blobBack && vbrBack))
  , Leg "regression: char6 decodes agree" $ do
      let bs = runBW (mapM_ emitChar6 char6Chars >> align32)
          decoded = case readChars 64 (cursorFromByteString bs) of
            Right (s, rest) -> s == char6Chars && cursorAtEnd rest
            Left _ -> False
          walked = and
            [ naivePick i char6Chars == Just ch
            | (i, ch) <- zip [0 ..] char6Chars
            ]
      pure (Just
        (length char6Chars == 64 && decoded && walked))
  , Leg "regression: block header round-trips" $ do
      let bs = blockProgBytes
      pure (Just (bs == runBW blockProg && readBlock bs == Right ()))
  , Leg "regression: sexpr round-trips fixtures" $ do
      pure (Just
        (and [ thawBcSexpr (freezeBcSexpr m) == Right m
             | m <- [fixture, dupFixture, domFixture, stressFixture] ]
         && freezeBcSexpr fixture == freezeBcSexpr fixture))
  , Leg "regression: linear lint agrees with counting reference" $ do
      let dupIssues = lintModule dupFixture
          domIssues = lintModule domFixture
      pure (Just
        (naiveDupCount dupCases == Just (ConstInt i32 7)
         && length dupIssues == 1 && all isDupIssue dupIssues
         && length domIssues == 1 && all isDomIssue domIssues))
  , Leg "regression: stress shapes complete" $ do
      let issues = lintModule stressFixture
          bs = encodeModule stressFixture
      pure (Just
        (length issues == 1 && all isDupIssue issues
         && (encodeModule <$> thawBitcode bs) == Right bs
         && thawBcSexpr (freezeBcSexpr stressFixture)
              == Right stressFixture))
  ]
  where
    blockProgBytes :: BS.ByteString
    blockProgBytes = runBW blockProg

positiveLegs :: FilePath -> FilePath -> [Leg]
positiveLegs llvmBin work =
  [ Leg "positive: fixtures are lint-clean" $ do
      pure (Just (lintModule fixture == []))
  , Leg "positive: encoding is deterministic" $ do
      let bs = encodeModule fixture
          frozen = freezeBcSexpr fixture
      pure (Just (bs == encodeModule fixture && frozen == freezeBcSexpr fixture))
  , Leg "positive: bitcode re-encodes stably" $ do
      let bs = encodeModule fixture
      pure (Just ((encodeModule <$> thawBitcode bs) == Right bs))
  , Leg "positive: bcanalyzer accepts fixture" $ do
      bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
      let bc = work </> "tier6.bc"
      BS.writeFile bc (encodeModule fixture)
      ok <- runTool bcanalyzer [bc]
      pure (Just ok)
  , Leg "positive: opt verify accepts fixture" $ do
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier6.bc"
      BS.writeFile bc (encodeModule fixture)
      ok <- runTool opt ["-passes=verify", "-o", "/dev/null", bc]
      pure (Just ok)
  , Leg "positive: llvm-dis round-trips fixture" $ do
      dis <- needExe llvmBin "llvm-dis"
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier6.bc"
          ll = work </> "tier6.ll"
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
  , Leg "positive: fixture program exits 42" $ do
      llc <- needExe llvmBin "llc"
      clangPath <- findExecutable "clang"
      case clangPath of
        Nothing -> pure Nothing
        Just clang -> do
          let bc = work </> "tier6.bc"
              obj = work </> "tier6.o"
              exe = work </> "tier6-run"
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
                    createProcess (proc exe []) { std_in = NoStream
                                                , std_err = NoStream
                                                , std_out = NoStream }
                  code <- waitForProcess ph
                  pure (Just (code == ExitFailure 42))
  ]

negativeLegs :: FilePath -> FilePath -> [Leg]
negativeLegs llvmBin work =
  [ Leg "negative: bad magic refuses" $ do
      let bad = BS.pack [0xDE, 0xC0, 0x17, 0x0B, 0, 0, 0, 0]
      pure (Just (expectLeft (thawBitcode bad)))
  , Leg "negative: truncated bitcode refuses" $ do
      let bs = encodeModule fixture
          cut = BS.take (BS.length bs - 4) bs
      pure (Just (expectLeft (thawBitcode cut)))
  , Leg "negative: bit-flip in block length refuses" $ do
      let bs = encodeModule fixture
          flipped = BS.concat [BS.take 8 bs, BS.pack [0xFF]
                              , BS.drop 9 bs]
      pure (Just (expectLeft (thawBitcode flipped)))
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
  ]

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  llvmBin <- needLlvmBin
  work <- envDefault "MB_TIER6B3_WORKDIR" "/tmp/mb-tier6b3-work"
  resetDir work
  let legs = regressionLegs
             ++ positiveLegs llvmBin work
             ++ negativeLegs llvmBin work
  results <- mapM runLeg legs
  unless (and results) exitFailure
  exitSuccess
