{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Multi-speed NoFib scaling runner (WO77).
--
-- Compiles each corpus kernel with @ghc -O2@ (apples-to-apples with the
-- @Native (ghc -O2)@ oracle) and times in-process warm execution with
-- 'System.CPUTime'. Every (program, speed) cell records the exact
-- stdout bytes so downstream backends can verify byte-identity.
--
-- Usage: @NofibScalingRunner [--reps N] [--only prog,...]@
module Main (main) where

import Data.Char (intToDigit, toLower)
import Data.List (intercalate)
import qualified Data.Set as Set
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.IORef (newIORef, readIORef, writeIORef)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import NofibScalingCorpus
  (NofibProgram(..), Tier(..),
   nofibScalingCorpus, obscuredSize)

-- | Escape a string as a JSON string literal.
--
-- B3: single-pass 'ShowS' difference-list rendering instead of
-- 'concatMap' (which re-copies the prefix once per escaped chunk).
-- See Note [B3 Native Driver Remaining Perf].
jsonStr :: String -> String
jsonStr s = '"' : build s
  where
    build [] = "\""
    build ('"' : cs) = '\\' : '"' : build cs
    build ('\\' : cs) = '\\' : '\\' : build cs
    build ('\n' : cs) = '\\' : 'n' : build cs
    build ('\r' : cs) = '\\' : 'r' : build cs
    build ('\t' : cs) = '\\' : 't' : build cs
    build (c : cs)
      | c < ' '   = '\\' : 'u' : hex4 (fromEnum c) (build cs)
      | otherwise = c : build cs
    -- Total: the caller passes 'fromEnum c' (never negative), so each
    -- 'mod 16' index lands in @[0..15]@ where 'intToDigit' is defined.
    hex4 n rest = intToDigit ((n `div` 4096) `mod` 16)
      : intToDigit ((n `div` 256) `mod` 16)
      : intToDigit ((n `div` 16) `mod` 16)
      : intToDigit (n `mod` 16) : rest

-- | Force full evaluation of a kernel output string.
forceOut :: String -> IO ()
forceOut s = do
  _ <- return $! length s
  return ()

-- | Time one cell: warm up once, auto-size repetitions to target ~200ms
-- of total CPU time (so microsecond kernels still get a stable reading),
-- then report mean CPU ns per run plus the (single) stdout.
--
-- Every evaluation draws its input size from a per-iteration 'IORef'
-- counter ('freshN'): without this, GHC's CSE would evaluate the kernel
-- once and time @reps@ re-forcings of an already-evaluated string. The
-- summed output lengths ('checksum') prove each repetition ran.
timeCell :: NofibProgram -> Tier -> Int -> IO (Integer, Int, Int, String)
timeCell prog tier repsWanted = do
  counter <- newIORef (0 :: Integer)
  let freshN = do
        c <- readIORef counter
        writeIORef counter $! c + 1
        -- 'c' is IO-opaque, so this is 'tierInputSize' to every observer
        -- but opaque to the optimizer; 'obscuredSize' additionally defeats
        -- compile-time constant folding of the tier table.
        return (obscuredSize (tierInputSize tier) + c - c)
  -- Warmup: force three full evaluations so first-touch code-page and
  -- allocator costs settle before the probe (matters for microsecond
  -- kernels where one cold evaluation dwarfs the steady state).
  n0 <- freshN
  let out = progKernel prog n0
  forceOut out
  nw1 <- freshN
  forceOut (progKernel prog nw1)
  nw2 <- freshN
  forceOut (progKernel prog nw2)
  -- Single probe run to size repetitions.
  n1 <- freshN
  startProbe <- getCPUTime
  forceOut (progKernel prog n1)
  endProbe <- getCPUTime
  let probeNs :: Integer
      probeNs = max 1 ((endProbe - startProbe) `div` 1000)
      autoReps :: Int
      autoReps = max 1 (min 200000 (fromIntegral (200000000 `div` probeNs)))
      reps = if repsWanted > 0 then repsWanted else autoReps
  start <- getCPUTime
  checksum <- go counter reps 0
  end <- getCPUTime
  let totalPicosec = end - start
      meanNs = totalPicosec `div` (1000 * fromIntegral reps)
  return (meanNs, reps, checksum, out)
  where
    go _ 0 acc = return acc
    go ref k acc = do
      c <- readIORef ref
      writeIORef ref $! c + 1
      let n = c
          o = progKernel prog (obscuredSize (tierInputSize tier) + n - n)
      l <- return $! length o
      go ref (k - 1) (acc + l)

-- | Total read of the @--reps@ count: a fully-consumed 'Int' literal
-- (negative values keep their historical meaning and select the
-- auto-sized count downstream). Anything else is a usage error, never
-- a 'Prelude.read' exception.
readReps :: String -> Maybe Int
readReps s = case (reads s :: [(Int, String)]) of
  [(n, "")] -> Just n
  [] -> Nothing
  (_ : _) -> Nothing

parseArgs :: [String] -> Either String (Int, [String])
parseArgs = go 0 []
  where
    go reps only [] = Right (reps, only)
    go _ only ("--reps" : n : rest) = case readReps n of
      Just r -> go r only rest
      Nothing -> Left ("invalid --reps value: " ++ n ++ " (want an integer)")
    go reps _ ("--only" : names : rest) =
      go reps (splitComma names) rest
    go reps only (_ : rest) = go reps only rest
    splitComma s = case break (== ',') s of
      (w, [])     -> [w | not (null w)]
      (w, _ : rs) -> w : splitComma rs

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> do
      hPutStrLn stderr ("nofib-scaling: " ++ err)
      exitFailure
    Right (repsOverride, only) -> do
      let progs = case only of
            [] -> nofibScalingCorpus
            -- B3: one set probe per program instead of an 'elem'
            -- scan of the name list per program.
            -- See Note [B3 Native Driver Remaining Perf].
            names -> let wanted = Set.fromList names
                     in [ p | p <- nofibScalingCorpus, progName p `Set.member` wanted ]
      if null progs
        then do
          hPutStrLn stderr "nofib-scaling: no matching programs"
          exitFailure
        else do
          -- Sacrificial first cell: absorbs one-time per-process GMP/RTS
          -- warmup so the recorded cells all start from steady state.
          case progs of
            (p0 : _) -> do
              let (firstFast, _, _) = progTiers p0
              _ <- timeCell p0 firstFast 1
              return ()
            [] -> return ()
          cells <- mapM (runProgram repsOverride) progs
          putStrLn "{"
          putStrLn "  \"cells\": ["
          putStrLn (intercalate ",\n" cells)
          putStrLn "  ]"
          putStrLn "}"
  where
    runProgram repsOverride prog = do
      let (fast, norm, slow) = progTiers prog
      fmap (intercalate ",\n" . (: [])) $ do
        rows <- mapM (runTier repsOverride prog) [fast, norm, slow]
        return (intercalate ",\n" rows)
    runTier repsOverride prog tier = do
      t0 <- getCurrentTime
      (meanNs, reps, checksum, out) <- timeCell prog tier repsOverride
      t1 <- getCurrentTime
      let wallMs = realToFrac (diffUTCTime t1 t0) * 1000 :: Double
      return $ "    {\"program\": " ++ jsonStr (progName prog)
            ++ ", \"speed\": " ++ jsonStr (map toLower (show (tierSpeed tier)))
            ++ ", \"input_size\": " ++ show (tierInputSize tier)
            ++ ", \"input_unit\": " ++ jsonStr (tierInputUnit tier)
            ++ ", \"args\": " ++ jsonStr (tierArgs tier)
            ++ ", \"reps\": " ++ show reps
            ++ ", \"checksum\": " ++ show checksum
            ++ ", \"mean_ns\": " ++ show meanNs
            ++ ", \"wall_ms\": " ++ show wallMs
            ++ ", \"stdout\": " ++ jsonStr out
            ++ "}"
