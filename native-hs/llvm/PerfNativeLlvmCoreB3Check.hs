-- SPDX-License-Identifier: Apache-2.0
-- | B3 perf check for the core LLVM lane: bitcode AST, writer,
-- reader, optimizer ('BitcodeOpt'), linter, sexp, typed closure
-- builder, Cmm and Mstg drivers (See Note [B3 LLVM Core Perf] in
-- 'BitcodeOpt').
--
-- * regression: the reference closure keeps every live function
--   and drops every dead one (positive progress counts), and
--   emission is deterministic (two encodings agree byte-for-byte,
--   and thaw/re-encode plus sexp freeze/thaw round-trips agree);
-- * positive (+): the 4x-scaled fixture runs within a linear
--   budget (time ratio below 8: linear work quadruples, quadratic
--   work would grow ~16x), and the scaled module is lint-clean
--   and audit-clean;
-- * negative (-): a module calling an unknown global is refused
--   before emission (no @.bc@ written), and truncated bitcode is
--   rejected by the reader.
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/<hash>-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \\
--   -Wincomplete-record-updates -Wincomplete-patterns \\
--   -Widentities -Wredundant-constraints -Wmissing-export-lists \\
--   -threaded -rtsopts \\
--   -inative-hs\/llvm --make \\
--   native-hs\/llvm\/PerfNativeLlvmCoreB3Check.hs \\
--   -outputdir \/tmp\/perf-llvm-core-b3-check\/obj \\
--   -o \/tmp\/perf-llvm-core-b3-check\/bin\/perf-llvm-core-b3-check
-- \/tmp\/perf-llvm-core-b3-check\/bin\/perf-llvm-core-b3-check \\
--   \/tmp\/perf-llvm-core-b3-work
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import BitcodeOpt (bcDeadSymbolElim)
import BitcodeLinter (lintModule)
import BitcodeSexpr (freezeBcSexpr, thawBcSexpr)
import LlvmIrQualityAudit (auditModuleQuality)

import qualified Data.ByteString as BS
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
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

mkCall :: String -> LlvmInst
mkCall c = mkCallTy (TyFun TyVoid [] False) c []

mkCallTy :: LlvmType -> String -> [LlvmValue] -> LlvmInst
mkCallTy ty c args = ICall TailNone CCC ty (ValGlobal c) args []

mkFunc :: String -> [String] -> LlvmFunc
mkFunc name callees =
  LlvmFunc name LInternal VDefault CCC TyVoid [] [] [] Nothing Nothing
    UANone Nothing
    (Just [LlvmBlock "entry" (map mkCall callees ++ [IRet Nothing])])

-- | Diamond with a join-point @phi@: exercises the writer's
-- per-block predecessor index ('validatePhis') plus the reader's
-- @phi@ round-trip on every encode.
chooseFunc :: LlvmFunc
chooseFunc =
  LlvmFunc "choose" LInternal VDefault CCC TyPtr [(TyInt 1, [])]
    [] [] Nothing Nothing UANone Nothing
    (Just [entryBlk, leftBlk, rightBlk, mergeBlk])
  where
    entryBlk = LlvmBlock "entry" [ICondBr (ValArg 0) "left" "right"]
    leftBlk = LlvmBlock "left" [IBr "merge"]
    rightBlk = LlvmBlock "right" [IBr "merge"]
    mergeBlk = LlvmBlock "merge"
      [ IPhi TyPtr [ (ValConstTy TyPtr ConstNull, "left")
                   , (ValConstTy TyPtr ConstNull, "right") ]
      , IRet (Just (TyPtr, ValTmp 0))
      ]

chooseCall :: LlvmInst
chooseCall = mkCallTy (TyFun TyPtr [TyInt 1] False) "choose"
  [ValConst (ConstInt (TyInt 1) 0)]

-- | Module with @nLive@ internal functions called by an external
-- @main@ plus @nDead@ unreachable internal functions.
mainMod :: Int -> Int -> LlvmModule
mainMod = mainModSalt 0

-- | 'mainMod' with a salted module name (see 'timeClosure').
mainModSalt :: Int -> Int -> Int -> LlvmModule
mainModSalt salt nLive nDead =
  LlvmModule "" "" ("coreb3_" ++ show salt) [] []
    (mainF : chooseFunc : lives ++ deads) False
  where
    -- 'main' calls every live function plus @choose@ (with a
    -- well-typed @i1@), so the diamond stays live through
    -- dead-symbol elimination.
    mainCalls = map mkCall ["f" ++ show i | i <- [1 .. nLive]]
      ++ [chooseCall]
    mainF = (mkFuncCalls "main" mainCalls) { funLinkage = LExternal }
    mkFuncCalls name calls =
      LlvmFunc name LInternal VDefault CCC TyVoid [] [] [] Nothing Nothing
        UANone Nothing
        (Just [LlvmBlock "entry" (calls ++ [IRet Nothing])])
    lives = [mkFunc ("f" ++ show i) [] | i <- [1 .. nLive]]
    deads = [mkFunc ("d" ++ show i) [] | i <- [1 .. nDead]]

liveNames :: LlvmModule -> [String]
liveNames m = [funName f | f <- modFuncs m]

-- | Time a closure run (min-of-5) in seconds. Every sample
-- rebuilds its module under a salt chained from the previous
-- sample's wall time through 'IO', so GHC's full-laziness
-- float-out cannot lift one sample's module (and its closure)
-- into a shared CAF: sharing would memoize the closure after
-- the first sample, read @0.0@ afterwards, and fake a perfect
-- ratio. The salt only renames the module, so every sample times
-- the same shape of work.
timeClosure :: Int -> IO Double
timeClosure n = do
  t1 <- one n 0
  t2 <- one n (saltOf t1)
  t3 <- one n (saltOf t2)
  t4 <- one n (saltOf t3)
  t5 <- one n (saltOf t4)
  pure (strictMinSample [t1, t2, t3, t4, t5])
  where
    saltOf t = round (t * 1e9) :: Int
    one k salt = do
      start <- getCurrentTime
      let m = mainModSalt salt k 0
          (m', dropped) = bcDeadSymbolElim m
          count = length (liveNames m')
      _ <- evaluate (dropped + count)
      end <- getCurrentTime
      pure (realToFrac (diffUTCTime end start))

-- | Total strict minimum over timed samples (INV-QUAL-004: no partial
-- 'minimum'): identical to 'minimum' on the non-empty sample list;
-- the empty arm is unreachable fail-closed evidence (every caller
-- supplies five samples). The accumulator is forced at each step so
-- no thunks accumulate.
strictMinSample :: [Double] -> Double
strictMinSample [] = 0
strictMinSample (x : xs) = go x xs
  where
    go acc [] = acc
    go acc (y : ys) =
      let acc2 = if y < acc then y else acc
       in acc2 `seq` go acc2 ys

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

legClosure :: IO Bool
legClosure = do
  let m = mainMod 200 37
      (m', dropped) = bcDeadSymbolElim m
      names = liveNames m'
      wantLive = "main" : "choose"
        : ["f" ++ show i | i <- [1 .. 200 :: Int]]
  pure (dropped == 37 && names == wantLive)

legDeterministic :: FilePath -> IO Bool
legDeterministic outdir = do
  let m = mainMod 200 37
      (m', _) = bcDeadSymbolElim m
      e1 = encodeModule m'
      e2 = encodeModule m'
  case thawBitcode e1 of
    Left err -> do
      hPutStrLn stderr ("thaw failed: " ++ err)
      pure False
    Right m2 -> do
      let e3 = encodeModule m2
      BS.writeFile (outdir </> "clean.bc") e1
      pure (e1 == e2 && e1 == e3)

legRoundTrips :: IO Bool
legRoundTrips = do
  let m = mainMod 120 11
      (m', _) = bcDeadSymbolElim m
      frozen = freezeBcSexpr m'
  case thawBcSexpr frozen of
    Left err -> do
      hPutStrLn stderr ("sexp thaw failed: " ++ err)
      pure False
    Right m2 -> pure (freezeBcSexpr m2 == frozen)

legScaling :: FilePath -> IO (Bool, Double)
legScaling outdir = do
  tSmall <- timeClosure 2000
  tBig <- timeClosure 8000
  let big = mainMod 8000 0
  BS.writeFile (outdir </> "clean-big.bc") (encodeModule big)
  let ratio = tBig / max tSmall 1e-9
  putStrLn ("scale: nSmall=2000 tSmall=" ++ show tSmall
    ++ " nBig=8000 tBig=" ++ show tBig ++ " ratio=" ++ show ratio)
  pure (ratio < 8, ratio)

legLintAudit :: IO Bool
legLintAudit = do
  let m = mainMod 8000 0
      (m', _) = bcDeadSymbolElim m
  pure (null (lintModule m') && auditModuleQuality m' == Right ())

legUnknownGlobal :: IO Bool
legUnknownGlobal = do
  let bad = (mkFunc "main" ["missing_callee"]) { funLinkage = LExternal }
      badMod = LlvmModule "" "" "bad" [] [] [bad] False
  res <- try (evaluate (BS.length (encodeModule badMod)))
    :: IO (Either SomeException Int)
  pure (case res of
    Left _ -> True
    Right _ -> False)

legTruncated :: IO Bool
legTruncated = do
  let m = mainMod 50 0
      good = encodeModule m
      cut = BS.take 24 good
  pure (case thawBitcode cut of
    Left _ -> True
    Right _ -> False)

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [dir] -> pure dir
    _ -> do
      hPutStrLn stderr "usage: perf-native-llvm-core-b3-check OUTDIR"
      exitFailure
  createDirectoryIfMissing True outdir
  results <- sequence
    [ runLeg (Leg "regression: closure keeps live and drops dead" legClosure)
    , runLeg (Leg "regression: emission is deterministic"
        (legDeterministic outdir))
    , runLeg (Leg "regression: thaw and sexp round-trips agree"
        legRoundTrips)
    , do
        (ok, _) <- legScaling outdir
        putStrLn ((if ok then "PASS " else "FAIL ")
          ++ "positive: scaling stays linear")
        pure ok
    , runLeg (Leg "positive: lint and audit accept scaled module"
        legLintAudit)
    , runLeg (Leg "negative: unknown global refused before emission"
        legUnknownGlobal)
    , runLeg (Leg "negative: truncated bitcode rejected by reader"
        legTruncated)
    ]
  unless (and results) exitFailure
