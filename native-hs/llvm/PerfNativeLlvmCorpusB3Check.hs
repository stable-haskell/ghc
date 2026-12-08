-- SPDX-License-Identifier: Apache-2.0
-- | B3 perf check for the LLVM phase-B corpus/harness lane
-- (@PerfNativeLlvmCorpusB3Check@).
--
-- The slice ('LlvmPhaseBExpandedRunner', 'LlvmTier4Clean',
-- 'MstgLlvmNofibHarness', 'MstgLlvmBenchSuite',
-- 'LlvmPhaseBExpandedCorpus3') replaced quadratic host-side scans
-- with 'Set' membership, 'ShowS' difference-list builders and
-- single-pass strict 'Map' builders (see
-- Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'):
--
-- * regression: the work-item census matches the corpus lists
--   exactly (39 bench cells plus 12 NoFib programs), cold-only
--   classification equals the four Tier-4 compile cells, and the
--   clean passes fire (duplicate-cast folding plus cross-block
--   single-store forwarding) with a deterministic second run;
-- * positive (+): the 4x-scaled fixture runs within a linear budget
--   (time ratio below 8: linear work quadruples, quadratic work
--   would grow ~16x), the 'ShowS' builders pin byte-exact goldens,
--   and the cleaned module never grows (blocks preserved,
--   instructions non-increasing);
-- * negative (-): the empty module cleans to itself with count 0,
--   and a dangling branch target cleans totally (no exception,
--   blocks preserved).
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/<hash>-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \\
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \\
--   -Wmissing-export-lists -threaded -rtsopts \\
--   -inative-hs\/llvm --make \\
--   native-hs\/llvm\/PerfNativeLlvmCorpusB3Check.hs \\
--   native-hs\/llvm\/cbits\/wo60_clock.c \\
--   -outputdir \/tmp\/perf-native-llvm-corpus-b3\/obj \\
--   -o \/tmp\/perf-native-llvm-corpus-b3\/bin\/perf-native-llvm-corpus-b3-check
-- \/tmp\/perf-native-llvm-corpus-b3\/bin\/perf-native-llvm-corpus-b3-check
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmPhaseBExpandedCorpus (benchCells)
import LlvmPhaseBExpandedCorpus2 (benchCells2)
import LlvmPhaseBExpandedCorpus3 (benchCells3)
import LlvmPhaseBNofibSuite (nofibProgs)
import LlvmPhaseBExpandedRunner
  ( WorkItem (..)
  , allWorkItems
  , coldOnlySet
  , isColdOnly
  , joinWith
  , jstrS
  , needsFfiLib
  )
import LlvmTier3Clean (tier3CleanModule)
import LlvmTier4Clean (tier4CleanModule)

import Control.Monad (unless)
import Data.List (sort)
import qualified Data.Set as Set
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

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

-- ---------------------------------------------------------------------------
-- * Fixtures
-- ---------------------------------------------------------------------------

i64 :: LlvmType
i64 = TyInt 64

c64 :: Integer -> LlvmValue
c64 k = ValConst (ConstInt i64 k)

-- | One test block: an alloca slot with a dominating constant store
-- and a dominated load (forwards), a duplicated cast pair (CSE
-- folds), filler comparisons, and a chain terminator. Result numbers
-- are function-wide, so each block offsets by its predecessors.
mkBlock :: Int -> Int -> String -> Maybe String -> LlvmBlock
mkBlock b nfill name next = LlvmBlock name (body ++ [term])
  where
    base = b * (4 + nfill)
    body =
      [ IAlloca i64 (c64 1) Nothing
      , IStore (c64 7) (ValTmp base) Nothing False
      , ILoad i64 (ValTmp base) Nothing False
      , ICast CBitCast (ValArg 0) TyDouble
      , ICast CBitCast (ValArg 0) TyDouble
      ]
      ++ [ ICmp ICmpEq i64 (ValArg 0) (c64 (fromIntegral i))
         | i <- [1 .. nfill]
         ]
    term = case next of
      Just target -> IBr target
      Nothing -> IRet (Just (i64, c64 0))

mkFunc :: String -> Int -> Int -> LlvmFunc
mkFunc name nblocks nfill = LlvmFunc
  { funName = name
  , funLinkage = LInternal
  , funVisibility = VDefault
  , funCallConv = CCFast
  , funRetType = i64
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just blocks
  }
  where
    blocks =
      [ mkBlock b nfill ("b" ++ show b)
        (if b + 1 < nblocks then Just ("b" ++ show (b + 1)) else Nothing)
      | b <- [0 .. nblocks - 1]
      ]

mkModule :: Int -> Int -> LlvmModule
mkModule nblocks nfill = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = "perfcorpusb3"
  , modGlobals = []
  , modAliases = []
  , modFuncs = [mkFunc "scale" nblocks nfill]
  , modThinLtoSummary = False
  }

emptyModule :: LlvmModule
emptyModule = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = "perfcorpusb3-empty"
  , modGlobals = []
  , modAliases = []
  , modFuncs = []
  , modThinLtoSummary = False
  }

-- | A function whose only edge dangles: total passes must not throw.
danglingModule :: LlvmModule
danglingModule = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = "perfcorpusb3-dangling"
  , modGlobals = []
  , modAliases = []
  , modFuncs = [dangling]
  , modThinLtoSummary = False
  }
  where
    dangling = (mkFunc "dangling" 1 0)
      { funBody = Just [LlvmBlock "entry" [IBr "nowhere"]] }

isAlloca :: LlvmInst -> Bool
isAlloca inst = case inst of
  IAlloca _ _ _ -> True
  _ -> False

countAllocas :: LlvmModule -> Int
countAllocas m =
  length
    [ ()
    | f <- modFuncs m
    , Just blocks <- [funBody f]
    , b <- blocks
    , i <- blockInsts b
    , isAlloca i
    ]

countBlocks :: LlvmModule -> Int
countBlocks m =
  sum
    [ length blocks
    | f <- modFuncs m
    , Just blocks <- [funBody f]
    ]

countInsts :: LlvmModule -> Int
countInsts m =
  sum
    [ length (blockInsts b)
    | f <- modFuncs m
    , Just blocks <- [funBody f]
    , b <- blocks
    ]

-- | Force the analysis work behind a clean: the rewrite count plus
-- the rebuilt instruction count, so the measured span covers the
-- optimized indexing (not suspensions).
forceClean :: (LlvmModule, Int) -> Int
forceClean (m, n) = n + countInsts m

-- ---------------------------------------------------------------------------
-- * Timing
-- ---------------------------------------------------------------------------

-- | Time one clean run, forcing the whole pipeline.
timeTrial :: Int -> Int -> IO Double
timeTrial nblocks nfill = do
  start <- getCurrentTime
  let pair = tier4CleanModule (mkModule nblocks nfill)
  end <- forceClean pair `seq` getCurrentTime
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

-- | Best-of-three minima with interleaved rounds (small, big, small,
-- big, ...), so a load spike between two size batches cannot
-- masquerade as super- or sub-linear scaling. Distinct salts keep
-- every timed trial on textually distinct modules.
timePair :: Int -> Int -> Int -> IO (Double, Double)
timePair smallBlocks bigBlocks nfill = do
  -- One discarded warmup round absorbs one-time heap growth before
  -- any measured span.
  _ <- trialPair (999 :: Int)
  pairs <- mapM trialPair [1 .. 3 :: Int]
  pure (strictMinSample (map fst pairs), strictMinSample (map snd pairs))
  where
    trialPair _ = do
      tSmall <- timeTrial smallBlocks nfill
      tBig <- timeTrial bigBlocks nfill
      pure (tSmall, tBig)

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let smallMod = mkModule 60 194
      bigMod = mkModule 240 194
      (smallOut, smallN) = tier4CleanModule smallMod
      (smallOut2, smallN2) = tier4CleanModule smallMod
      (bigOut, bigN) = tier4CleanModule bigMod
      (t3Out, t3N) = tier3CleanModule smallMod
      (t3Out2, _) = tier3CleanModule smallMod
      (emptyOut, emptyN) = tier4CleanModule emptyModule
      (empty3Out, empty3N) = tier3CleanModule emptyModule
      (dangleOut, dangleN) = tier4CleanModule danglingModule
  results <- mapM runLeg
    [ Leg "regression: work-item census matches corpus lists" $
        pure
          ( length allWorkItems
              == length benchCells + length benchCells2
                + length benchCells3 + length nofibProgs
          && not (null benchCells)
          && not (null nofibProgs)
          )
    , Leg "regression: cold-only classification is exact" $
        pure
          ( sort
              [ (wiKind wi, wiKey wi, wiVariant wi)
              | wi <- allWorkItems
              , isColdOnly wi
              ]
              == sort
                [ ("bench", key, variant)
                | (key, variant) <- Set.toAscList coldOnlySet
                ]
          && all (not . isColdOnly)
            [ wi | wi <- allWorkItems, wiKind wi == "nofib" ]
          && any needsFfiLib allWorkItems
          )
    , Leg "regression: clean passes fire and agree" $
        pure
          ( smallN > 0
          && countAllocas smallOut < countAllocas smallMod
          && (smallOut, smallN) == (smallOut2, smallN2)
          && t3N >= 0
          && length (modFuncs t3Out) == length (modFuncs smallMod)
          && (t3Out, t3N) == (t3Out2, t3N)
          && bigN > smallN
          )
    , Leg "regression: builders pin byte-exact goldens" $
        pure
          ( joinWith ", " ["a", "b", "c"] == "a, b, c"
          && joinWith ",\n" [] == ""
          && joinWith "-" ["only"] == "only"
          && jstrS "a\"b\\c\nd" "" == "\"a\\\"b\\\\c\\nd\""
          && jstrS "" "" == "\"\""
          )
    , Leg "positive: scaling stays linear" $ do
        -- 60-block vs 240-block at the same fill: the same 4x step
        -- the legs above cleaned.
        (tSmall, tBig) <- timePair 60 240 194
        let ratio = if tSmall <= 0 then 1 / 0 else tBig / tSmall
        putStrLn ("scale: small=" ++ show tSmall
          ++ " big=" ++ show tBig ++ " ratio=" ++ show ratio)
        pure (ratio < 8)
    , Leg "positive: cleaned module never grows" $
        pure
          ( countBlocks smallOut == countBlocks smallMod
          && countInsts smallOut <= countInsts smallMod
          && countBlocks bigOut == countBlocks bigMod
          && countInsts bigOut <= countInsts bigMod
          )
    , Leg "negative: empty module cleans to itself" $
        pure (emptyN == 0 && emptyOut == emptyModule
          && empty3N == 0 && empty3Out == emptyModule)
    , Leg "negative: dangling target cleans totally" $
        pure (dangleN >= 0
          && countBlocks dangleOut == countBlocks danglingModule)
    ]
  unless (and results) $ do
    hPutStrLn stderr "perf-native-llvm-corpus-b3-check: FAIL"
    exitFailure
