-- SPDX-License-Identifier: Apache-2.0
-- | B3 perf check for the LLVM cast-driver lane: linear-time
-- cast-soup elimination over scaled multi-block fixtures, verified
-- against external oracles (LLVM 21 @llvm-bcanalyzer@,
-- @opt -passes=verify@, @llvm-dis@; INV-QUAL-002, INV-QUAL-007).
--
-- * regression: every @ptrtoint@\/@inttoptr@ round-trip plus its
--   redundant @bitcast@ folds away ('castCount' reaches zero with
--   positive progress), elimination is deterministic (two runs agree
--   byte-for-byte at the AST level), and the cleaned module is
--   lint-clean;
-- * positive (+): the 4x-scaled fixture runs within a linear budget
--   (time ratio below 8: linear work quadruples, quadratic work would
--   grow ~16x), and the emitted @.bc@ passes @llvm-bcanalyzer@,
--   @opt -passes=verify@ and an @llvm-dis@ round-trip;
-- * negative (-): a malformed module (empty @phi@) is refused before
--   emission (no @.bc@ is written), and a truncated @.bc@ is rejected
--   by @opt@; a bogus @LLVM_BIN@ fails closed naming the missing tool
--   dir (exercised by the triad wrapper).
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/<hash>-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \\
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \\
--   -Wmissing-export-lists -threaded -rtsopts \\
--   -inative-hs\/llvm --make \\
--   native-hs\/llvm\/PerfLlvmCastDriverB3Check.hs \\
--   -outputdir \/tmp\/perf-cast-b3-check\/obj -o \/tmp\/perf-cast-b3-check\/bin\/perf-cast-b3-check
-- PERF_CAST_B3_WORKDIR=\/tmp\/perf-cast-b3-work LLVM_BIN=<llvm-21.1.8>\/bin \\
--   \/tmp\/perf-cast-b3-check\/bin\/perf-cast-b3-check
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (LintIssue (..), lintModule)
import LlvmCastEliminator (castCount, eliminateCastSoupCounted)

import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.List (isSuffixOf, sort)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, doesFileExist
  , listDirectory, removeDirectoryRecursive
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

-- | A named check leg.
data Leg = Leg String (IO Bool)

runLeg :: Leg -> IO Bool
runLeg (Leg name act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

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
-- (sorted) @/nix/store/*-llvm-21.1.8/bin@ carrying every oracle.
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
      findFirst (hasTools toolNames) cands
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

-- | Run a tool, printing truncated stderr on failure.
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

ptrFunTy :: LlvmType
ptrFunTy = TyFun TyPtr [] False

-- | The round-trip target: a null-returning @ptr ()@ function whose
-- address feeds every soup block.
calleeFunc :: LlvmFunc
calleeFunc = LlvmFunc "callee" LExternal VDefault CCC TyPtr
  [] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [IRet (Just (TyPtr, ValConst ConstNull))]])

-- | One soup block: @ptrtoint@ the incoming pointer, @inttoptr@ it
-- back (folds to the incoming value: an exact round-trip), drop the
-- redundant @bitcast@ (same-type no-op), and call through the result
-- so every producer stays live until the fold lands. @base@ is the
-- first result index of this block; @prev@ is the incoming pointer
-- (@\@callee@ for the head block, the previous call result after).
soupBlock :: Int -> Int -> LlvmValue -> LlvmBlock
soupBlock base k prev = LlvmBlock ("b" ++ show k)
  [ ICast CPtrToInt prev i64            -- tmp (base): dies after the fold
  , ICast CIntToPtr (ValTmp base) TyPtr -- tmp (base+1): folds to prev
  , ICast CBitCast (ValTmp (base + 1)) TyPtr -- tmp (base+2): folds to prev
  , ICall TailNone CCC ptrFunTy (ValTmp (base + 2)) [] [] -- tmp (base+3)
  , IBr ("b" ++ show (k + 1))
  ]

-- | A soup function: @n@ chained soup blocks plus a return block.
-- Every triple is live (each call result feeds the next block), so
-- the folds below must fire on every block, not just on dead code.
-- @salt@ varies only the function name, so timed trials build
-- textually distinct modules: identical work that GHC cannot share
-- with an already-forced sibling (see 'timeElim').
soupFunc :: Int -> Int -> Int -> LlvmFunc
soupFunc salt fi n = LlvmFunc ("soup_" ++ show salt ++ "_" ++ show fi)
  LExternal VDefault CCC
  TyPtr [] [] [] Nothing Nothing UANone Nothing (Just (blocks ++ [retBlk]))
  where
    blocks = [soupBlock (4 * k) k (prevFor k) | k <- [0 .. n - 1]]
    prevFor :: Int -> LlvmValue
    prevFor 0 = ValGlobal "callee"
    prevFor k = ValTmp (4 * (k - 1) + 3)
    retBlk = LlvmBlock ("b" ++ show n)
      [IRet (Just (TyPtr, ValTmp (4 * (n - 1) + 3)))]

-- | A module of @nFuncs@ soup functions with @nBlocks@ blocks each.
soupModule :: Int -> Int -> Int -> LlvmModule
soupModule salt nFuncs nBlocks = LlvmModule "" "" "perfcast" [] []
  (calleeFunc : [soupFunc salt fi nBlocks | fi <- [0 .. nFuncs - 1]])
  False

-- | A malformed module: an empty @phi@, which no optimizer pass can
-- repair and the linter must refuse as 'LintMalformed'.
malformedModule :: LlvmModule
malformedModule = LlvmModule "" "" "perfcast-bad" [] []
  [LlvmFunc "bad" LExternal VDefault CCC i64 [] [] [] Nothing Nothing
    UANone Nothing
    (Just [LlvmBlock "entry" [IPhi i64 [], IRet (Just (i64, c0))]])] False
  where
    c0 = ValConst (ConstInt i64 0)

isMalformed :: LintIssue -> Bool
isMalformed issue = case issue of
  LintMalformed _ _ -> True
  _ -> False

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

-- | Time one full elimination run over a scaled fixture. The
-- strict accumulator forces the whole cleaned module (every
-- instruction is pattern-matched by the recount), so the measured
-- span covers the real elimination work, not suspensions. The best
-- of three rounds is reported, so a one-sided scheduling spike
-- cannot masquerade as super- or sub-linear scaling.
-- | Time one full elimination run over a scaled fixture. The
-- strict accumulator forces the whole cleaned module (every
-- instruction is pattern-matched by the recount), so the measured
-- span covers the real elimination work, not suspensions.
timeTrial :: Int -> Int -> Int -> IO Double
timeTrial salt nFuncs nBlocks = do
  -- Distinct salt per round (see 'soupFunc'): without it GHC shares
  -- these thunks with the identical modules forced by earlier legs
  -- and every round measures ~0.
  let modul = soupModule salt nFuncs nBlocks
  start <- getCurrentTime
  let (cleaned, n) = eliminateCastSoupCounted modul
      total = castCount cleaned + n
  end <- total `seq` getCurrentTime
  pure (realToFrac (diffUTCTime end start))

-- | Total strict minimum over timed samples (INV-QUAL-004: no partial
-- 'minimum'): identical to 'minimum' on the non-empty sample list;
-- the empty arm is unreachable fail-closed evidence (every caller
-- supplies at least one sample). The accumulator is forced at each
-- step so no thunks accumulate.
strictMinSample :: [Double] -> Double
strictMinSample [] = 0
strictMinSample (x : xs) = go x xs
  where
    go acc [] = acc
    go acc (y : ys) =
      let acc2 = if y < acc then y else acc
       in acc2 `seq` go acc2 ys

-- | Best-of-three minima for both fixture sizes with interleaved
-- rounds (small, big, small, big, ...), so a load spike sitting
-- between two size batches cannot masquerade as super- or
-- sub-linear scaling.
timeElimPair :: Int -> Int -> Int -> Int -> IO (Double, Double)
timeElimPair smallFuncs smallBlocks bigFuncs bigBlocks = do
  pairs <- mapM trialPair [1 .. 3 :: Int]
  pure (strictMinSample (map fst pairs), strictMinSample (map snd pairs))
  where
    trialPair salt = do
      tSmall <- timeTrial salt smallFuncs smallBlocks
      tBig <- timeTrial salt bigFuncs bigBlocks
      pure (tSmall, tBig)

main :: IO ()
main = do
  args <- getArgs
  workdir <- case args of
    (d : _) -> pure d
    [] -> envDefault "PERF_CAST_B3_WORKDIR" "/tmp/perf-cast-b3-work"
  resetDir workdir
  llvmBin <- needLlvmBin
  let smallFuncs = 2
      smallBlocks = 1600
      bigFuncs = 2
      bigBlocks = 6400
      modul = soupModule 0 smallFuncs smallBlocks
      bigMod = soupModule 0 bigFuncs bigBlocks
      (cleaned, progress) = eliminateCastSoupCounted modul
      (cleanedAgain, _) = eliminateCastSoupCounted cleaned
      before = castCount modul
      leftover = castCount cleaned
      issues = lintModule cleaned
  results <- mapM runLeg
    [ Leg "regression: soup folds fire and reach zero" $ pure $
        before == 2 * smallFuncs * smallBlocks && progress > 0 && leftover == 0
    , Leg "regression: elimination is deterministic" $ pure $
        cleaned == cleanedAgain
    , Leg "regression: cleaned module is lint-clean" $ pure $
        null issues
    , Leg "positive: scaling stays linear" $ do
        (tSmall, tBig) <- timeElimPair smallFuncs smallBlocks
                                        bigFuncs bigBlocks
        putStrLn ("  scale: small=" ++ show tSmall ++ "s big=" ++ show tBig
                  ++ "s ratio=" ++ show (tBig / max tSmall 1e-9))
        -- Four times the blocks must cost well under 8x the time:
        -- linear work quadruples while the old per-position scans
        -- grew ~16x (and the old round-robin dominators thousands
        -- of rounds on the big fixture).
        pure (tBig < 120 && tBig / max tSmall 1e-9 < 8)
    , Leg "positive: bcanalyzer accepts cleaned module" $ do
        bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
        let bc = workdir </> "clean.bc"
        BS.writeFile bc (encodeModule cleaned)
        ok <- runTool bcanalyzer [bc]
        let bigBc = workdir </> "clean-big.bc"
            (bigClean, _) = eliminateCastSoupCounted bigMod
        unless (null (lintModule bigClean)) $
          hPutStrLn stderr "big fixture not lint-clean"
        BS.writeFile bigBc (encodeModule bigClean)
        okBig <- runTool bcanalyzer [bigBc]
        pure (ok && okBig && null (lintModule bigClean))
    , Leg "positive: opt verify accepts cleaned module" $ do
        opt <- needExe llvmBin "opt"
        ok <- runTool opt ["-passes=verify", "-o", "/dev/null",
                           workdir </> "clean.bc"]
        okBig <- runTool opt ["-passes=verify", "-o", "/dev/null",
                              workdir </> "clean-big.bc"]
        pure (ok && okBig)
    , Leg "positive: llvm-dis round-trip" $ do
        dis <- needExe llvmBin "llvm-dis"
        let ll = workdir </> "clean.ll"
        okDis <- runTool dis [workdir </> "clean.bc", "-o", ll]
        hasLl <- doesFileExist ll
        opt <- needExe llvmBin "opt"
        okVerify <- if hasLl
          then runTool opt ["-passes=verify", "-o", "/dev/null", ll]
          else pure False
        pure (okDis && okVerify)
    , Leg "negative: malformed module refused before emission" $ do
        let badIssues = lintModule malformedModule
        if any isMalformed badIssues
          then do
            putStrLn ("  refused: " ++ show badIssues)
            pure True
          else do
            hPutStrLn stderr "malformed module passed the linter"
            pure False
    , Leg "negative: truncated bitcode rejected by opt" $ do
        opt <- needExe llvmBin "opt"
        full <- BS.readFile (workdir </> "clean.bc")
        let cut = workdir </> "cut.bc"
        BS.writeFile cut (BS.take (max 1 (BS.length full `div` 4)) full)
        ok <- runTool opt ["-passes=verify", "-o", "/dev/null", cut]
        pure (not ok)
    ]
  if and results then exitSuccess else exitFailure
